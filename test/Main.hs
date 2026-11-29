-- | Tests that run under SDL's @offscreen@ video driver, so they exercise real
-- SDL calls without needing a display.
module Main (main) where

import Control.Exception (try)
import Data.Either (isLeft)
import System.Environment (lookupEnv, setEnv)
import System.Exit (exitFailure)
import Prelude hiding (init, quit)
import Test.HUnit

import SDL3.High
import SDL3.High.Internal (SdlException, failWith)

main :: IO ()
main = do
  -- The suite renders for real, so it needs a video driver. Prefer whatever
  -- the caller chose, but fall back to SDL's offscreen driver so it also runs
  -- where no display exists (CI, Nix builds).
  setupVideoDriver
  counts <- runTestTT tests
  if errors counts + failures counts == 0 then pure () else exitFailure

-- | Use @SDL_VIDEODRIVER@ if it is set, otherwise select @offscreen@.
setupVideoDriver :: IO ()
setupVideoDriver = do
  current <- lookupEnv "SDL_VIDEODRIVER"
  case current of
    Just _ -> pure ()
    Nothing -> setEnv "SDL_VIDEODRIVER" "offscreen"


tests :: Test
tests =
  TestList
    [ TestLabel "geometry" geometryTests
    , TestLabel "color" colorTests
    , TestLabel "session" sessionTests
    , TestLabel "render" renderTests
    ]

geometryTests :: Test
geometryTests =
  TestList
    [ "toFRect/fromFRect roundtrip" ~:
        fromFRect (toFRect (Rect 10 20 30 40)) ~?= Rect 10 20 30 40
    , "rectContains inside" ~:
        rectContains (Rect 0 0 100 100) (Point 50 50) ~? "contains interior"
    , "rectContains far edge is exclusive" ~:
        not (rectContains (Rect 0 0 100 100) (Point 100 50)) ~? "excludes far edge"
    , "rectIntersection overlap" ~:
        rectIntersection (Rect 0 0 100 100) (Rect 50 50 100 100) ~?= Just (Rect 50 50 50 50)
    , "rectIntersection disjoint" ~:
        rectIntersection (Rect 0 0 10 10) (Rect 20 20 10 10) ~?= Nothing
    , "rectUnion" ~:
        rectUnion (Rect 0 0 10 10) (Rect 20 20 10 10) ~?= Rect 0 0 30 30
    , "rectIsEmpty" ~:
        rectIsEmpty (Rect 0 0 0 10) ~? "zero width is empty"
    , "translatePoint" ~:
        translatePoint (Point 1 2) (Size 10 20) ~?= Point 11 22
    , "pointInFRect" ~:
        pointInFRect (FRect 0 0 10 10) (FPoint 5 5) ~? "contains interior"
    ]

colorTests :: Test
colorTests =
  TestList
    [ "rgb has an opaque alpha" ~: alpha8 (rgb 1 2 3) ~?= 255
    , "toFColor/fromFColor roundtrip" ~:
        fromFColor (toFColor (rgba 10 20 30 40)) ~?= rgba 10 20 30 40
    , "blend at 0" ~: blend 0 red blue ~?= red
    , "blend at 1" ~: blend 1 red blue ~?= blue
    , "blend clamps above 1" ~: blend 5 red blue ~?= blue
    , "luminance of black is 0" ~: luminance black ~?= 0
    , "luminance of white is 1" ~:
        abs (luminance white - 1) < 1e-6 ~? "white is full brightness"
    , "withAlpha" ~: alpha8 (withAlpha 7 red) ~?= 7
    ]

sessionTests :: Test
sessionTests =
  TestList
    [ "withSdl initialises the subsystem" ~:
        withSdl [Video] do
          up <- wasInit [Video]
          assertBool "video should be initialised" up
    , "withSdl tears the subsystem down" ~: do
        withSdl [Video] (pure ())
        up <- wasInit [Video]
        assertBool "video should be down" (not up)
    , "linkedVersion reports SDL 3" ~: do
        Version {versionBranch} <- getVersion
        case versionBranch of
          (major : _) -> assertEqual "major version" 3 major
          [] -> assertFailure "empty version"
    , "a failed call raises SdlException" ~: do
        result <- try (withSdl [Video] (failWith "deliberate")) :: IO (Either SdlException ())
        assertBool "expected an exception" (isLeft result)
    ]

renderTests :: Test
renderTests =
  TestList
    [ "window keeps its configured size" ~:
        withSdl [Video, Events] $
          withWindow hiddenConfig {cfgSize = Size 320 240} \window -> do
            Size w h <- getWindowSize window
            assertEqual "width" 320 w
            assertEqual "height" 240 h
    , "window title roundtrip" ~:
        withSdl [Video, Events] $
          withWindow hiddenConfig {cfgTitle = "before"} \window -> do
            setWindowTitle window "after"
            title <- getWindowTitle window
            assertEqual "title" "after" title
    , "renderer output size matches the window" ~:
        withSdl [Video, Events] $
          withWindow hiddenConfig {cfgSize = Size 320 240} \window ->
            withRenderer window \renderer -> do
              Size w h <- getOutputSize renderer
              assertEqual "output width" 320 w
              assertEqual "output height" 240 h
    , "clear sets the whole target" ~:
        withSdl [Video, Events] $
          withWindow hiddenConfig {cfgSize = Size 64 64} \window ->
            withRenderer window \renderer -> do
              clear renderer (rgb 10 20 30)
              present renderer
              pixel <- readPixel renderer 32 32
              assertEqual "pixel" (rgb 10 20 30) (withAlpha 255 pixel)
    , "fillRect paints inside, leaves outside" ~:
        withSdl [Video, Events] $
          withWindow hiddenConfig {cfgSize = Size 64 64} \window ->
            withRenderer window \renderer -> do
              clear renderer black
              setDrawColor renderer red
              fillRect renderer (frectAt (fpoint 8 8) (Size 16 16))
              present renderer
              inside <- readPixel renderer 12 12
              outside <- readPixel renderer 48 48
              assertEqual "inside alpha" 255 (alpha8 inside)
              assertEqual "inside red" 255 (red8 inside)
              assertEqual "inside green" 0 (green8 inside)
              assertEqual "outside red" 0 (red8 outside)
    , "drawRect outlines but does not fill" ~:
        withSdl [Video, Events] $
          withWindow hiddenConfig {cfgSize = Size 64 64} \window ->
            withRenderer window \renderer -> do
              clear renderer black
              setDrawColor renderer white
              drawRect renderer (frectAt (fpoint 8 8) (Size 40 40))
              present renderer
              edge <- readPixel renderer 8 8
              middle <- readPixel renderer 28 28
              assertEqual "edge red" 255 (red8 edge)
              assertEqual "middle red" 0 (red8 middle)
    , "pollEvents drains an empty queue" ~:
        withSdl [Video, Events] do
          events <- pollEvents
          assertEqual "event count" 0 (length events)
    ]
 where
  hiddenConfig = defaultWindowConfig {cfgFlags = flagHidden}
