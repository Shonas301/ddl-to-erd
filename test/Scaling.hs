-- | pathological inputs that used to go quadratic. each shape is timed at 64k and 256k, best
-- of 3. before the fix 4x the input cost 13x+ the time (2-40s+ at 256k); linear is ~4x.
module Scaling (tests) where

import Control.Exception (evaluate)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import DdlToErd (ddlToMermaid)
import GHC.Clock (getMonotonicTime)
import System.Mem (getAllocationCounter, performMajorGC)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCaseInfo)
import Text.Printf (printf)

-- 4x input may cost at most this much more time, once it's slow enough to measure
maxRatio, floorSecs, ceilSecs :: Double
maxRatio = 8
floorSecs = 0.5
ceilSecs = 10

tests :: TestTree
tests =
    testGroup
        "scaling"
        [ scales "unique columns" $ fill "create table t (" (\i -> "c" <> i <> " int unique") ", " ");\n"
        , scales "tiny tables" $ fill "" (\i -> "create table t" <> i <> " (id int);\n") "" ""
        , scales "fk columns" $
            fill
                "create table p (id int primary key);\ncreate table c ("
                (\i -> "c" <> i <> " int references p(id)")
                ", "
                ");\n"
        , scales "alters" $
            fill
                ""
                (\i -> "create table t" <> i <> " (id int);\nalter table t" <> i <> " add unique (id);\n")
                ""
                ""
        , scales "column modifiers" $ fill "create table t (c int" (const " not null") "" ");\n"
        , scales "long type" $ fill "create table t (c" (const " a") "" ");\n"
        , scales "nested parens" nested
        , scales "shared key column" $
            fill
                "create table t (a int"
                (\i -> ", unique (a, b" <> i <> "), foreign key (a, x" <> i <> ") references p (a, b)")
                ""
                ");\n"
        , scales "names that scrub alike" $ fill "" alike "" ""
        , amplify "x"
        , amplify "\x1D54F"
        , lean
        ]

scales :: String -> (Int -> Text) -> TestTree
scales name gen = testCaseInfo name $ do
    small <- best (gen 65536)
    big <- best (gen 262144)
    let report = printf "64k %.3fs, 256k %.3fs (%.1fx)" small big (big / small)
    assertBool report (big < ceilSecs && (big < floorSecs || big < maxRatio * small))
    pure report

-- each run gets its own copy (leading spaces differ) so nothing is shared between them
best :: Text -> IO Double
best input = minimum <$> mapM timed [T.replicate i " " <> input | i <- [0 .. 2]]
  where
    timed copy = do
        _ <- evaluate (T.length copy)
        performMajorGC
        start <- getMonotonicTime
        _ <- evaluate (T.length (ddlToMermaid copy))
        subtract start <$> getMonotonicTime

-- a long child name is repeated per fk; capped names keep the output linear. the cap is in
-- bytes, so 4-byte chars can't stretch it
amplify :: Text -> TestTree
amplify c = testCaseInfo ("long name per fk, " <> show c) $ do
    let input =
            fill
                ("create table \"" <> T.replicate (131072 `div` size c) c <> "\" (")
                (\i -> "c" <> i <> " int references p")
                ", "
                ");\n"
                262144
        size = BS.length . encodeUtf8
        (inBytes, outBytes) = (size input, size (ddlToMermaid input))
    assertBool (printf "output %d bytes for %d in" outBytes inBytes) (outBytes < 8 * inBytes)
    pure (printf "%d bytes in, %d out" inBytes outBytes)

-- ~32k untyped columns: linear, but the constant factor had a 5s budget on a slow box nearly
-- spent. allocation stands in for cpu, wall time is too noisy at this size
lean :: TestTree
lean = testCaseInfo "untyped columns allocation" $ do
    let input = fill "create table t(" (const "a") "," ");\n" 65000
    _ <- evaluate (T.length input)
    before <- getAllocationCounter
    _ <- evaluate (T.length (ddlToMermaid input))
    after <- getAllocationCounter
    let perByte = fromIntegral (before - after) / fromIntegral (T.length input) :: Double
        report = printf "%.0f bytes allocated per input byte" perByte
    assertBool report (perByte < maxAlloc)
    pure report
  where
    -- 2736 before the lexer kept lowercase words and columns were forced as parsed
    maxAlloc = 2000

-- head, then numbered items joined by sep until the text reaches size, then tail
fill :: Text -> (Text -> Text) -> Text -> Text -> Int -> Text
fill hd item sep tl size = T.concat (hd : go 0 (T.length hd + T.length tl)) <> tl
  where
    go :: Int -> Int -> [Text]
    go i n
        | n >= size = []
        | otherwise =
            let s = (if i == 0 then "" else sep) <> item (T.pack (show i))
             in s : go (i + 1) (n + T.length s)

-- every "b<controls>" scrubs to b, and the b_k it would get next is already a table
alike :: Text -> Text
alike i = "create table \"b" <> T.map ctrl i <> "\" ();\ncreate table b_" <> i <> " ();\n"
  where
    ctrl d = toEnum (fromEnum d - fromEnum '0' + 1)

nested :: Int -> Text
nested size = "create table t (c int" <> T.replicate k "(" <> T.replicate k ")" <> ");\n"
  where
    k = size `div` 2
