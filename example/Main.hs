-- | Entry point for the ported SDL3 examples.
--
-- With no arguments it lists what is available; with a name it runs that one.
-- SDL's own examples live in its @examples/@ directory; each module under
-- @Examples.@ mirrors one of them.
--
-- > sdl3-examples                # list
-- > sdl3-examples renderer/clear # run one
module Main (main) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Examples
import Examples.Common (Example (..))

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> listExamples
    [name] -> runExample (Text.pack name)
    _ -> usage

listExamples :: IO ()
listExamples = do
  Text.putStrLn "Ported SDL3 examples:"
  mapM_ display examples
 where
  display (name, e) = Text.putStrLn ("  " <> name <> "  —  " <> exampleTitle e)

runExample :: Text -> IO ()
runExample name =
  case findExample name of
    Just e -> exampleRun e
    Nothing -> do
      Text.putStrLn ("No such example: " <> name)
      listExamples
      exitFailure

usage :: IO ()
usage = do
  Text.putStrLn "usage: sdl3-examples [example-name]"
  listExamples
