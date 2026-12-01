-- | List or run the ported SDL3 examples.
module Main (main) where

import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import Examples
import Examples.Demo04Bytepusher qualified as Bytepusher

main :: IO ()
main = getArgs >>= \case
  [] -> listExamples
  ["--help"] -> putStrLn usage >> listExamples
  "--frames" : count : args
    | Just n <- readMaybe count, n >= 0 -> runExample (Just n) args
  args -> runExample Nothing args

listExamples :: IO ()
listExamples = do
  Text.putStrLn "Ported SDL3 examples:"
  mapM_ display examples
 where
  display (name, ex) = Text.putStrLn ("  " <> name <> "  —  " <> ex.title)

runExample :: Maybe Int -> [String] -> IO ()
runExample budget args = case args of
  ["demo/bytepusher", "--builtin"] -> execute Bytepusher.exampleWithBuiltinRom
  ["demo/bytepusher", rom] -> execute (Bytepusher.exampleWithRom rom)
  [name] | Just ex <- findExample (Text.pack name) -> execute ex
  [name] -> hPutStrLn stderr ("No such example: " <> name) >> invalid
  _ -> invalid
 where
  invalid = hPutStrLn stderr usage >> exitFailure
  execute ex = case budget of
    Nothing -> ex.run
    Just count -> ex.runForFrames count

usage :: String
usage = "usage: sdl3-middle [--frames N] EXAMPLE [ROM | --builtin (demo/bytepusher only)]"
