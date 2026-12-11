-- | every test/golden/X.sql is rendered and diffed against X.mmd.
-- regen expectations with: cabal test --test-options=--accept
module Golden (tests) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import DdlToErd (ddlToMermaid)
import System.FilePath (replaceExtension, takeBaseName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (findByExtension, goldenVsString)

goldenDir :: FilePath
goldenDir = "test/golden"

tests :: IO TestTree
tests = do
    sqls <- sort <$> findByExtension [".sql"] goldenDir
    pure . testGroup "golden" $ map golden sqls

golden :: FilePath -> TestTree
golden sql = goldenVsString (takeBaseName sql) (replaceExtension sql ".mmd") (render sql)

render :: FilePath -> IO LBS.ByteString
render sql = LBS.fromStrict . encodeUtf8 . ddlToMermaid . decodeUtf8Lenient <$> BS.readFile sql
