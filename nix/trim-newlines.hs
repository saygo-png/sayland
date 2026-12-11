-- | Removes blank lines at the end of the files it is given.
-- Writes only the files it changes, as treefmt tells changed files by their modification time.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString.Char8 as B
import System.Environment (getArgs)

main :: IO ()
main = do
  files <- getArgs
  forM_ files $ \file -> do
    contents <- B.readFile file
    let trimmed = trimNewlines contents
    unless (trimmed == contents) $ B.writeFile file trimmed

-- | Drops the newlines at the end, then puts one back if there were any.
trimNewlines :: B.ByteString -> B.ByteString
trimNewlines contents
  | B.null text || text == contents = text
  | otherwise = B.snoc text '\n'
  where
    text = B.dropWhileEnd (== '\n') contents
