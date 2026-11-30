-- | The ported SDL3 examples, selectable from the command line.
--
-- Each module under @Examples.@ mirrors one program from SDL's own
-- @examples/@ directory. Run the @sdl3-examples@ executable with no argument
-- to list them, or pass the path SDL uses:
--
-- > sdl3-examples renderer/clear
module Examples
  ( Example (..)
  , examples
  , findExample
  ) where

import Data.List (find)
import Data.Text (Text)

import Examples.Common (Example (..))
import Examples.Renderer01Clear qualified as Clear
import Examples.Renderer02Primitives qualified as Primitives

-- | Every ported example, keyed by the path SDL uses for it.
examples :: [(Text, Example)]
examples =
  [ ("renderer/clear", Clear.example)
  , ("renderer/primitives", Primitives.example)
  ]

-- | Look an example up by name.
findExample :: Text -> Maybe Example
findExample name = snd <$> find ((== name) . fst) examples
