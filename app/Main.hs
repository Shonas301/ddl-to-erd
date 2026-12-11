module Main (main) where

import Data.ByteString qualified as BS
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import DdlToErd (ddlToMermaid)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr, stdin, stdout)

-- bytes in/out + explicit utf8 so windows code pages don't mangle text
main :: IO ()
main = do
    args <- getArgs
    input <- case args of
        [] -> BS.hGetContents stdin
        ["-"] -> BS.hGetContents stdin
        [flag] | flag `elem` ["-h", "--help"] -> usage >> exitSuccess
        [path] -> BS.readFile path
        _ -> usage >> exitFailure
    BS.hPut stdout . encodeUtf8 . ddlToMermaid $ decodeUtf8Lenient input

usage :: IO ()
usage = hPutStrLn stderr "usage: ddl-to-erd [FILE | -]  (reads stdin when no file)"
