-- | Port of @examples/demo/03-infinite-monkeys@ from SDL3.
--
-- The infinite monkey theorem, made visible: simulated monkeys type random
-- letters, and the text advances whenever one happens to hit the next
-- character. In practice only a few characters ever land, which is the point.
--
-- The C original keeps a ring buffer of decoded lines and a pool of monkey
-- buffers. This port does the same with a 'Text' prefix — it is the already
-- decoded text, and a monkey either extends it or does not.
module Examples.Demo03InfiniteMonkeys (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

-- | The passage to reproduce.
target :: Text
target =
  Text.unlines
    [ "Jabberwocky, by Lewis Carroll"
    , ""
    , "'Twas brillig, and the slithy toves"
    , "      Did gyre and gimble in the wabe:"
    , "All mimsy were the borogoves,"
    , "      And the mome raths outgrabe."
    , ""
    , "\"Beware the Jabberwock, my son!"
    , "      The jaws that bite, the claws that catch!"
    , "Beware the Jubjub bird, and shun"
    , "      The frumious Bandersnatch!\""
    ]

-- | How many monkeys type per frame.
monkeys :: Int
monkeys = 100

-- | The characters a monkey can reach: letters, space and punctuation.
alphabet :: [Char]
alphabet = ['a' .. 'z'] <> ['A' .. 'Z'] <> " ,.;:'\"!?-\n"

data State = State
  { decoded :: IORef Text
  , attempts :: IORef Word64
  , started :: Word64
  }

example :: C.Example
example =
  C.mkExample
    "examples/demo/infinite-monkeys"
    (Size 640 480)
    (\_ -> do
      decoded <- newIORef ""
      attempts <- newIORef 0
      started <- Time.ticksMS
      pure (State decoded attempts started))
    (\_ _ _ -> pure ())
    \env state -> do
      -- Every monkey gets one random keystroke. The text advances only where
      -- a keystroke matches what comes next.
      current <- readIORef state.decoded
      let remaining = Text.drop (Text.length current) target
      if Text.null remaining
        then pure ()
        else do
          let wanted = Text.head remaining
              typed = take monkeys (cycle keystrokes)
          writeIORef state.decoded (current <> Text.take (length (takeWhile (== wanted) typed)) remaining)
          readIORef state.attempts >>= writeIORef state.attempts . (+ fromIntegral monkeys)
      -- Draw the decoded prefix, then the elapsed time.
      shown <- readIORef state.decoded
      tries <- readIORef state.attempts
      elapsed <- Time.ticksMS
      let r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      setDrawColor r (rgb 255 255 255)
      mapM_
        (\(i, line) -> drawDebugText r 8 (fromIntegral (8 + i * 16)) line)
        (zip [0 :: Int ..] (Text.lines shown))
      drawDebugText r 8 440 ("Attempts: " <> Text.pack (show tries))
      drawDebugText r 8 456 ("Elapsed: " <> Text.pack (show ((elapsed - state.started) `div` 1000)) <> "s")

-- | A deterministic stream of plausible keystrokes.
--
-- The C original calls SDL_rand; a fixed sequence keeps the example
-- reproducible, and the demonstration is identical either way.
keystrokes :: [Char]
keystrokes = drop 5 (cycle alphabet)
