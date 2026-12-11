-- | sql ddl in, mermaid erDiagram out.
module DdlToErd (ddlToMermaid) where

import Control.Monad ((>=>))
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.List (find, tails)
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T

data Tok = Word Text | Quoted Text | Sym Char | Junk
    deriving (Eq, Show)

data Col = Col {colName :: Text, colType :: Text, colNotNull :: Bool}

data Con = Pk [Text] | Uk [Text] | Fk [Text] Text

data Table = Table
    { tblName :: Text
    , tblCols :: [Col]
    , tblPk :: [Text]
    , tblUniques :: [[Text]]
    , tblFks :: [([Text], Text)]
    }

-- | render ddl as a mermaid erDiagram; unknown statements are skipped.
ddlToMermaid :: Text -> Text
ddlToMermaid = render . foldl step [] . splitTop ';' . lexSql

step :: [Table] -> [Tok] -> [Table]
step tables st
    | Just t <- createTable st =
        if any (eqCI (tblName t) . tblName) tables then tables else tables ++ [t]
    | Just (n, cons) <- alterTable st =
        [if eqCI n (tblName t) then foldl addCon t cons else t | t <- tables]
    | otherwise = tables

-- lexer

lexSql :: Text -> [Tok]
lexSql s = case T.uncons s of
    Nothing -> []
    Just (c, r)
        | isSpace c -> lexSql r
        | "--" `T.isPrefixOf` s -> lexSql (T.dropWhile (/= '\n') r)
        | "/*" `T.isPrefixOf` s -> lexSql (dropPast "*/" (T.drop 1 r))
        | c == '\'' -> Junk : lexSql (skipString r)
        | c == '$', Just (tag, rest) <- dollarTag r -> Junk : lexSql (dropPast tag rest)
        | c == '"' || c == '`' -> quoted (T.singleton c) r
        | c == '[' -> bracket r
        | c `elem` ("(),;.[]" :: String) -> Sym c : lexSql r
        | isWordChar c -> let (w, rest) = T.span isWordChar s in Word w : lexSql rest
        | otherwise -> Junk : lexSql r
  where
    quoted close r = let (q, rest) = T.breakOn close r in Quoted q : lexSql (T.drop 1 rest)
    -- [] and [3] are array suffixes, not identifiers
    bracket r
        | let inner = fst (T.breakOn "]" r)
        , not (T.null inner)
        , not (T.all isDigit inner) =
            quoted "]" r
        | otherwise = Sym '[' : lexSql r

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '_'

dropPast :: Text -> Text -> Text
dropPast end t = T.drop (T.length end) (snd (T.breakOn end t))

skipString :: Text -> Text
skipString t = case T.uncons (T.dropWhile (`notElem` ("'\\" :: String)) t) of
    Just ('\\', r) -> skipString (T.drop 1 r)
    Just (_, r) | "'" `T.isPrefixOf` r -> skipString (T.drop 1 r)
    Just (_, r) -> r
    Nothing -> T.empty

dollarTag :: Text -> Maybe (Text, Text)
dollarTag r = case T.uncons rest of
    Just ('$', rest') -> Just ("$" <> name <> "$", rest')
    _ -> Nothing
  where
    (name, rest) = T.span isWordChar r

-- token helpers

kw :: Text -> Tok -> Bool
kw k (Word w) = T.toLower w == k
kw _ _ = False

kwIn :: [Text] -> Tok -> Bool
kwIn ks t = any (`kw` t) ks

ident :: Tok -> Maybe Text
ident (Word w) = Just w
ident (Quoted q) = Just q
ident _ = Nothing

startsKw :: [Text] -> [Tok] -> Bool
startsKw ks ts = length ts >= length ks && and (zipWith kw ks ts)

dropKw :: [Text] -> [Tok] -> [Tok]
dropKw ks ts = if startsKw ks ts then drop (length ks) ts else ts

depthStep :: Int -> Tok -> Int
depthStep d (Sym '(') = d + 1
depthStep d (Sym ')') = max 0 (d - 1)
depthStep d _ = d

-- split on a symbol at paren depth 0
splitTop :: Char -> [Tok] -> [[Tok]]
splitTop c = go 0 []
  where
    go _ acc [] = [reverse acc]
    go d acc (t : ts)
        | d == 0, t == Sym c = reverse acc : go d [] ts
        | otherwise = go (depthStep d t) (t : acc) ts

-- break before the first depth-0 position where p matches the rest
breakTop :: ([Tok] -> Bool) -> [Tok] -> ([Tok], [Tok])
breakTop p = go 0 []
  where
    go _ acc [] = (reverse acc, [])
    go d acc (t : ts)
        | d == 0, p (t : ts) = (reverse acc, t : ts)
        | otherwise = go (depthStep d t) (t : acc) ts

-- depth-0 tokens only, parens dropped
depth0 :: [Tok] -> [Tok]
depth0 = go 0
  where
    go _ [] = []
    go d (t : ts)
        | t == Sym '(' || t == Sym ')' = go (depthStep d t) ts
        | d == 0 = t : go d ts
        | otherwise = go d ts

-- contents up to the matching close paren, and what follows
inParens :: [Tok] -> Maybe ([Tok], [Tok])
inParens = go (0 :: Int) []
  where
    go _ _ [] = Nothing
    go d acc (t : ts) = case t of
        Sym ')' | d == 0 -> Just (reverse acc, ts)
        Sym ')' -> go (d - 1) (t : acc) ts
        Sym '(' -> go (d + 1) (t : acc) ts
        _ -> go d (t : acc) ts

-- schema-qualified name, last part kept
qualName :: [Tok] -> Maybe (Text, [Tok])
qualName (t : rest) | Just n <- ident t = case rest of
    Sym '.' : more | Just r <- qualName more -> Just r
    _ -> Just (n, rest)
qualName _ = Nothing

colList :: [Tok] -> Maybe ([Text], [Tok])
colList (Sym '(' : ts) = do
    (inner, rest) <- inParens ts
    pure (mapMaybe (listToMaybe >=> ident) (splitTop ',' inner), rest)
colList _ = Nothing

-- statements

createTable :: [Tok] -> Maybe Table
createTable (c : ts) | kw "create" c = case dropWhile (kwIn mods) ts of
    t : rest | kw "table" t -> do
        (n, afterName) <- qualName (dropKw ["if", "not", "exists"] rest)
        body <- case afterName of
            Sym '(' : more -> fst <$> inParens more
            _ -> Nothing
        let (cols, cons) = mconcat (map item (splitTop ',' body))
        pure (foldl addCon (Table n cols [] [] []) cons)
    _ -> Nothing
  where
    mods = ["temp", "temporary", "unlogged", "global", "local"]
createTable _ = Nothing

alterTable :: [Tok] -> Maybe (Text, [Con])
alterTable (a : t : ts)
    | kw "alter" a
    , kw "table" t = do
        (n, actions) <- qualName (dropKw ["only"] (dropKw ["if", "exists"] ts))
        pure (n, mapMaybe addAction (splitTop ',' actions))
  where
    addAction (x : rest) | kw "add" x = tableCon (dropConstraint rest)
    addAction _ = Nothing
alterTable _ = Nothing

dropConstraint :: [Tok] -> [Tok]
dropConstraint (c : _ : rest) | kw "constraint" c = rest
dropConstraint ts = ts

tableCon :: [Tok] -> Maybe Con
tableCon ts = case ts of
    p : k : rest | kw "primary" p, kw "key" k -> Pk . fst <$> colList rest
    u : rest
        | kw "unique" u ->
            Uk . fst <$> colList (skipName (dropWhile (kwIn ["key", "index"]) rest))
    f : k : rest
        | kw "foreign" f
        , kw "key" k -> do
            (cols, afterCols) <- colList (skipName rest)
            case afterCols of
                r : more | kw "references" r -> Fk cols . fst <$> qualName more
                _ -> Nothing
    _ -> Nothing
  where
    skipName (x : rest@(Sym '(' : _)) | Just _ <- ident x = rest
    skipName xs = xs

item :: [Tok] -> ([Col], [Con])
item ts = case dropConstraint ts of
    t : _ | kwIn ["check", "fulltext", "spatial", "exclude", "like", "period"] t -> none
    t : rest | kwIn ["key", "index"] t, isIndex rest -> none
    ts'@(t : _) | kwIn ["primary", "unique", "foreign"] t -> ([], maybeToList (tableCon ts'))
    t : rest | Just n <- ident t -> column n rest
    _ -> none
  where
    none = ([], [])
    isIndex (Sym '(' : _) = True
    isIndex (x : Sym '(' : _) | Just _ <- ident x = True
    isIndex (x : _) = kw "using" x
    isIndex [] = False

column :: Text -> [Tok] -> ([Col], [Con])
column n rest = ([Col n (typeText ty) (pk || hasKw ["not", "null"])], cons)
  where
    (ty, mods) = breakTop isTerm rest
    isTerm xs = startsKw ["character", "set"] xs || any (kwIn terms) (take 1 xs)
    terms =
        [ "primary"
        , "not"
        , "null"
        , "unique"
        , "references"
        , "default"
        , "check"
        , "constraint"
        , "collate"
        , "generated"
        , "auto_increment"
        , "autoincrement"
        , "comment"
        , "on"
        , "as"
        , "key"
        , "charset"
        ]
    top = depth0 mods
    hasKw ks = any (startsKw ks) (tails top)
    pk = hasKw ["primary", "key"]
    ref = find (startsKw ["references"]) (tails top) >>= qualName . drop 1
    cons = [Pk [n] | pk] ++ [Uk [n] | hasKw ["unique"]] ++ [Fk [n] p | Just (p, _) <- [ref]]

addCon :: Table -> Con -> Table
addCon t (Pk cs) = t{tblPk = cs}
addCon t (Uk cs) = t{tblUniques = tblUniques t ++ [cs]}
addCon t (Fk cs p) = t{tblFks = tblFks t ++ [(cs, p)]}

-- emitting

render :: [Table] -> Text
render ts = T.unlines ("erDiagram" : concatMap entity ts ++ concatMap (rels ts) ts)

entity :: Table -> [Text]
entity t
    | null (tblCols t) = ["    " <> entName (tblName t)]
    | otherwise = ["    " <> entName (tblName t) <> " {"] ++ map attr (tblCols t) ++ ["    }"]
  where
    attr c = "        " <> T.unwords ([colType c, attrName (colName c)] ++ keys (colName c))
    keys c =
        [ T.intercalate ", " ks
        | let ks = ["PK" | isPk c] ++ ["FK" | isFk c] ++ ["UK" | isUk c && not (isPk c)]
        , not (null ks)
        ]
    isPk c = elemCI c (tblPk t)
    isFk c = any (elemCI c . fst) (tblFks t)
    isUk c = any (\u -> length u == 1 && elemCI c u) (tblUniques t)

rels :: [Table] -> Table -> [Text]
rels tables t = map rel (tblFks t)
  where
    rel (cs, p) =
        T.concat
            [ "    "
            , entName (parent p)
            , " "
            , left cs
            , "--"
            , right cs
            , " "
            , entName (tblName t)
            , " : \""
            , T.filter (/= '"') (T.intercalate ", " cs)
            , "\""
            ]
    parent p = maybe p tblName (find (eqCI p . tblName) tables)
    left cs = if all notNull cs then "||" else "|o"
    notNull c = elemCI c (tblPk t) || any (\x -> colNotNull x && eqCI c (colName x)) (tblCols t)
    right cs = if any (\k -> not (null k) && all (`elemCI` cs) k) keySets then "o|" else "o{"
    keySets = tblPk t : tblUniques t

eqCI :: Text -> Text -> Bool
eqCI a b = T.toCaseFold a == T.toCaseFold b

elemCI :: Text -> [Text] -> Bool
elemCI x = any (eqCI x)

isAsciiAlpha :: Char -> Bool
isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

isPlain :: Char -> Bool
isPlain c = isAsciiAlpha c || isDigit c || c == '_'

entName :: Text -> Text
entName n = case T.uncons n of
    Just (c, _) | (isAsciiAlpha c || c == '_') && T.all isPlain n -> n
    _ -> "\"" <> T.filter (/= '"') n <> "\""

attrName :: Text -> Text
attrName = prefixUnless (\c -> isAsciiAlpha c || c == '_') "c" . T.map safe
  where
    safe c = if isPlain c then c else '_'

-- words joined by _ (also after a closing group), junk-bearing groups dropped, then mermaid-safe
typeText :: [Tok] -> Text
typeText ts = if T.null raw then "any" else prefixUnless isAsciiAlpha "t" (T.map safe raw)
  where
    kept = dropJunkGroups ts
    raw = T.concat (zipWith piece (Junk : kept) kept)
    piece prev t = (if joins prev && isWordTok t then "_" else "") <> tokText t
    joins prev = isWordTok prev || prev == Sym ')' || prev == Sym ']'
    safe c = if isPlain c || c `elem` ("()[]-" :: String) then c else '_'

dropJunkGroups :: [Tok] -> [Tok]
dropJunkGroups (Sym '(' : ts)
    | Just (inner, after) <- inParens ts
    , Junk `elem` inner =
        dropJunkGroups after
dropJunkGroups (t : ts) = t : dropJunkGroups ts
dropJunkGroups [] = []

isWordTok :: Tok -> Bool
isWordTok (Word _) = True
isWordTok (Quoted _) = True
isWordTok _ = False

tokText :: Tok -> Text
tokText (Word w) = w
tokText (Quoted q) = q
tokText (Sym c) = T.singleton c
tokText Junk = ""

prefixUnless :: (Char -> Bool) -> Text -> Text -> Text
prefixUnless ok p x = case T.uncons x of
    Just (c, _) | ok c -> x
    _ -> p <> x
