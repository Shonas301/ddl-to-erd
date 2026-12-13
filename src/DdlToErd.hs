-- | sql ddl in, mermaid erDiagram out.
module DdlToErd (ddlToMermaid) where

import Control.Monad ((>=>))
import Data.Char (
    GeneralCategory (Format, LineSeparator, ParagraphSeparator),
    generalCategory,
    isAlphaNum,
    isAsciiLower,
    isAsciiUpper,
    isControl,
    isDigit,
    isSpace,
 )
import Data.Foldable qualified as F
import Data.Function (on)
import Data.List (find, sortOn, tails)
import Data.Map.Strict qualified as M
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import Data.Sequence (Seq, (|>))
import Data.Set (Set)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TB

-- a word carries its lowercase too, so keyword checks don't redo it per check
data Tok = Word !Text !Text | Quoted !Text | Sym !Char | Junk
    deriving (Eq, Show)

data Col = Col {colName :: !Text, colType :: !Text, colNotNull :: !Bool}

data Con = Pk [Text] | Uk [Text] | Fk [Text] Text

-- strict cols (see forceList) so a parsed table holds no tokens
data Table = Table
    { tblName :: !Text
    , tblCols :: ![Col]
    , tblPk :: [Text]
    , tblUniques :: !(Seq [Text])
    , tblFks :: !(Seq ([Text], Text))
    }

-- case-folded name -> (first-seen position, table)
type Tables = M.Map Text (Int, Table)

-- | render ddl as a mermaid erDiagram; unknown statements are skipped.
ddlToMermaid :: Text -> Text
ddlToMermaid = render . F.foldl' step M.empty . splitTop ';' . lexSql

-- first create wins, later alters land on it
step :: Tables -> [Tok] -> Tables
step tables st
    | Just t <- createTable st = M.insertWith (const id) (ci (tblName t)) (M.size tables, t) tables
    | Just (n, cons) <- alterTable st =
        M.adjust (\(i, t) -> (,) i $! F.foldl' addCon t cons) (ci n) tables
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
        | isWordChar c -> case T.span isWordChar s of
            (w, rest) -> let !t = Word w (lower w) in t : lexSql rest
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

-- most sql is lowercase already; share it rather than copy
lower :: Text -> Text
lower w = if T.all (\c -> isAsciiLower c || isDigit c || c == '_') w then w else T.toLower w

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
kw k (Word _ lw) = lw == k
kw _ _ = False

kwIn :: [Text] -> Tok -> Bool
kwIn ks t = any (`kw` t) ks

ident :: Tok -> Maybe Text
ident (Word w _) = Just w
ident (Quoted q) = Just q
ident _ = Nothing

-- no length on ts: callers walk tails, so that would be quadratic
startsKw :: [Text] -> [Tok] -> Bool
startsKw (k : ks) (t : ts) = kw k t && startsKw ks ts
startsKw ks _ = null ks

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

-- spine and elements
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- statements

createTable :: [Tok] -> Maybe Table
createTable (c : ts) | kw "create" c = case dropWhile (kwIn mods) ts of
    t : rest | kw "table" t -> do
        (n, afterName) <- qualName (dropKw ["if", "not", "exists"] rest)
        body <- case afterName of
            Sym '(' : more -> fst <$> inParens more
            _ -> Nothing
        let parts = map item (splitTop ',' body)
            cols = forceList (concatMap fst parts)
        pure (F.foldl' addCon (Table n cols [] mempty mempty) (concatMap snd parts))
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

-- strict so the modifier tokens can go once the column is parsed
column :: Text -> [Tok] -> ([Col], [Con])
column n rest = ([col], cons)
  where
    !col = Col n (typeText ty) (pk || hasKw ["not", "null"])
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
    ref = maybeToList (find (startsKw ["references"]) (tails top) >>= qualName . drop 1)
    !cons = forceList ([Pk [n] | pk] ++ [Uk [n] | hasKw ["unique"]] ++ [Fk [n] p | (p, _) <- ref])

addCon :: Table -> Con -> Table
addCon t (Pk cs) = t{tblPk = cs}
addCon t (Uk cs) = t{tblUniques = tblUniques t |> cs}
addCon t (Fk cs p) = t{tblFks = tblFks t |> (cs, p)}

-- emitting

render :: Tables -> Text
render byName = unlinesB ("erDiagram" : concatMap (entity name) ts ++ concatMap (rels name) ts)
  where
    ts = map snd (sortOn fst (M.elems byName))
    -- tables first so they keep their names, then fk targets that were never created
    names = nameMap (map tblName ts ++ missing)
    missing = [p | t <- ts, (_, p) <- F.toList (tblFks t), M.notMember (ci p) byName]
    name n = M.findWithDefault "_" (ci n) names

-- T.unlines holds every line until it has them all; a builder drops each once it's copied
unlinesB :: [Text] -> Text
unlinesB = TL.toStrict . TB.toLazyText . foldMap (\l -> TB.fromText l <> TB.singleton '\n')

entity :: (Text -> Text) -> Table -> [Text]
entity name t
    | null (tblCols t) = ["    " <> name (tblName t)]
    | otherwise = ["    " <> name (tblName t) <> " {"] ++ map attr (tblCols t) ++ ["    }"]
  where
    attr c = T.concat ("        " : colType c : " " : attrName (colName c) : keys (colName c))
    -- no case fold per column when the table has no keys
    keys n
        | all S.null [pks, fks, uks] = []
        | otherwise =
            [ " " <> T.intercalate ", " ks
            | let k = ci n
            , let ks = ["PK" | isPk k] ++ ["FK" | isFk k] ++ ["UK" | isUk k && not (isPk k)]
            , not (null ks)
            ]
    isPk = (`S.member` pks)
    isFk = (`S.member` fks)
    isUk = (`S.member` uks)
    pks = ciSet (tblPk t)
    fks = ciSet (foldMap fst (tblFks t))
    uks = ciSet [u | [u] <- F.toList (tblUniques t)]

rels :: (Text -> Text) -> Table -> [Text]
rels name t = map rel (F.toList (tblFks t))
  where
    rel (cs, p) =
        T.concat
            [ "    "
            , name p
            , " "
            , left ks
            , "--"
            , right ks
            , " "
            , child
            , " : \""
            , scrub (T.intercalate ", " cs)
            , "\""
            ]
      where
        ks = ciSet cs
    child = name (tblName t)
    left cs = if cs `S.isSubsetOf` notNull then "||" else "|o"
    notNull = ciSet (tblPk t) <> ciSet [colName x | x <- tblCols t, colNotNull x]
    right cs = if any (any (`S.isSubsetOf` cs) . keysFrom) (S.toList cs) then "o|" else "o{"
    -- each pk/unique set filed under its rarest column, so a fk only tries sets it could cover
    -- and a column shared by many sets doesn't make every fk try them all
    keysFrom c = M.findWithDefault [] c keyIndex
    keyIndex = M.fromListWith (++) [(rarest k, [k]) | k <- S.toList keySets]
    rarest k = snd (minimum [(M.findWithDefault 0 c uses, c) | c <- S.toList k])
    uses = M.fromListWith (+) [(c, 1 :: Int) | k <- S.toList keySets, c <- S.toList k]
    keySets = S.fromList [k | ks <- tblPk t : F.toList (tblUniques t), let k = ciSet ks, not (S.null k)]

ci :: Text -> Text
ci = T.toCaseFold

ciSet :: [Text] -> Set Text
ciSet = S.fromList . map ci

isAsciiAlpha :: Char -> Bool
isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

isPlain :: Char -> Bool
isPlain c = isAsciiAlpha c || isDigit c || c == '_'

-- ci name -> entity name. scrub and the cut can render distinct tables alike and mermaid
-- would merge them, so later ones get _2, _3, .. skipping any name already rendered
nameMap :: [Text] -> M.Map Text Text
nameMap raws = M.map quoteName (fst (F.foldl' assign (M.empty, M.empty) named))
  where
    named = [(ci r, baseName r) | r <- raws]
    taken = S.fromList (map snd named)
    -- next maps a base name to the suffix it tries next
    assign acc@(done, next) (k, b)
        | M.member k done = acc
        | otherwise = case M.lookup b next of
            Nothing -> (M.insert k b done, M.insert b (2 :: Int) next)
            Just i -> let (b', i') = fresh b i in (M.insert k b' done, M.insert b i' next)
    fresh b i
        | c `S.member` taken = fresh b (i + 1)
        | otherwise = (c, i + 1)
      where
        c = b <> "_" <> T.pack (show i)

-- scrubbed and cut to 128 utf-8 bytes, since the child name repeats per fk. mermaid throws
-- on a quoted name of only spaces, so blank is _
baseName :: Text -> Text
baseName raw = case capBytes 128 (scrub raw) of
    x | T.all isSpace x -> "_"
    x -> x

-- whole chars only
capBytes :: Int -> Text -> Text
capBytes n t = T.take (length (takeWhile (<= n) (scanl1 (+) (map utf8Len (T.unpack t))))) t
  where
    utf8Len c
        | c < '\x80' = 1
        | c < '\x800' = 2
        | c < '\x10000' = 3
        | otherwise = 4 :: Int

-- bare when plain and not a mermaid keyword, else quoted. a bare line ending in "direction"
-- would join the next line into a direction statement, so that's quoted too
quoteName :: Text -> Text
quoteName n = case T.uncons n of
    Just (c, _)
        | isAsciiAlpha c || c == '_'
        , T.all isPlain n
        , T.toLower n `notElem` reserved
        , not ("direction" `T.isSuffixOf` T.toLower n) ->
            n
    _ -> "\"" <> n <> "\""
  where
    reserved =
        ["erdiagram", "style", "classdef", "class", "subgraph", "end", "one", "many", "to"]
            ++ ["acctitle", "accdescr"]

-- drop what mermaid reads as structure inside a quoted name or label: line breaks, quotes,
-- %% directives, braces, html tags, #x; / &x; entities, markdown backticks, $$ katex, ~x~
-- generics and the ﬂ°x¶ß entity form mermaid decodes itself. markdown bold/italic is only
-- cosmetic, and _ is common in names, so * and _ stay
scrub :: Text -> Text
scrub = defuseDirection . T.filter keep
  where
    keep c = not (isControl c || isBreakOrFormat c) && c `notElem` dropped
    dropped = "\"%\\{}<>;`$~\xFB02\xB6" :: String
    isBreakOrFormat c = generalCategory c `elem` [Format, LineSeparator, ParagraphSeparator]

-- mermaid takes any line holding "direction tb" (or bt, lr, rl) as a direction statement
defuseDirection :: Text -> Text
defuseDirection = T.concat . go . T.groupBy ((==) `on` isSpace)
  where
    go (w : sp : x : rest)
        | T.all isSpace sp
        , "direction" `T.isSuffixOf` T.toLower w
        , T.toLower (T.take 2 x) `elem` ["tb", "bt", "lr", "rl"] =
            w : "_" : go (x : rest)
    go (x : rest) = x : go rest
    go [] = []

-- mermaid lexes a leading pk/fk/uk word in an attribute as a key marker
unKey :: Text -> Text
unKey x = case T.splitAt 2 x of
    (k, rest)
        | T.toLower k `elem` ["pk", "fk", "uk"]
        , maybe True (not . isPlain . fst) (T.uncons rest) ->
            k <> "_" <> rest
    _ -> x

attrName :: Text -> Text
attrName = unKey . prefixUnless (\c -> isAsciiAlpha c || c == '_') "c" . T.map safe
  where
    safe c = if isPlain c then c else '_'

-- words joined by _ (also after a closing group), junk-bearing groups dropped, then mermaid-safe
typeText :: [Tok] -> Text
typeText ts = if T.null raw then "any" else unKey (prefixUnless isAsciiAlpha "t" (T.map safe raw))
  where
    kept = dropJunkGroups ts
    raw = T.concat (zipWith piece (Junk : kept) kept)
    piece prev t = (if joins prev && isWordTok t then "_" else "") <> tokText t
    joins prev = isWordTok prev || prev == Sym ')' || prev == Sym ']'
    safe c = if isPlain c || c `elem` ("()[]-" :: String) then c else '_'

-- a clean group is kept whole rather than rescanned per nested paren
dropJunkGroups :: [Tok] -> [Tok]
dropJunkGroups (Sym '(' : ts)
    | Just (inner, after) <- inParens ts =
        [x | Junk `notElem` inner, x <- Sym '(' : inner ++ [Sym ')']] ++ dropJunkGroups after
dropJunkGroups (t : ts) = t : dropJunkGroups ts
dropJunkGroups [] = []

isWordTok :: Tok -> Bool
isWordTok (Word _ _) = True
isWordTok (Quoted _) = True
isWordTok _ = False

tokText :: Tok -> Text
tokText (Word w _) = w
tokText (Quoted q) = q
tokText (Sym c) = T.singleton c
tokText Junk = ""

prefixUnless :: (Char -> Bool) -> Text -> Text -> Text
prefixUnless ok p x = case T.uncons x of
    Just (c, _) | ok c -> x
    _ -> p <> x
