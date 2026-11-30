-- | Port of @examples/renderer/10-geometry@ from SDL3.
--
-- Three demonstrations of 'drawGeometry': a vertex-coloured triangle, the
-- first half of a textured triangle, and the whole texture as two triangles
-- sharing vertices through an index buffer.
module Examples.Renderer10Geometry (example) where

import Examples.Common qualified as C
import Examples.Common (Env (..), checkerTexture, rgbF)

import SDL3.High
import SDL3.High.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/renderer/geometry"
    (Size 640 480)
    (\env -> checkerTexture (env.renderer) 160 120)
    (\_ _ _ -> pure ())
    \env texture -> do
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          extent = 200 + 200 * scale
          r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      -- A triangle whose corners are red, green and blue.
      drawGeometry r Nothing
        [ Vertex (FPoint 320 ((480 - extent) / 2)) (rgbF 255 0 0) uvOrigin
        , Vertex (FPoint ((640 + extent) / 2) ((480 + extent) / 2)) (rgbF 0 255 0) uvOrigin
        , Vertex (FPoint ((640 - extent) / 2) ((480 + extent) / 2)) (rgbF 0 0 255) uvOrigin
        ]

      -- The top-left half of the texture.
      drawGeometry r (Just texture)
        [ Vertex (FPoint 10 10) plainWhite (FPoint 0 0)
        , Vertex (FPoint 150 10) plainWhite (FPoint 1 0)
        , Vertex (FPoint 10 150) plainWhite (FPoint 0 1)
        ]

      -- The same half moved right, plus a fourth vertex so two triangles can
      -- share an edge — i.e. the entire texture. The index buffer that C uses
      -- is expressed here by listing the shared vertices twice.
      let quad =
            [ Vertex (FPoint 460 10) plainWhite (FPoint 0 0)
            , Vertex (FPoint 600 10) plainWhite (FPoint 1 0)
            , Vertex (FPoint 460 150) plainWhite (FPoint 0 1)
            , Vertex (FPoint 600 150) plainWhite (FPoint 1 1)
            ]
      drawGeometry r (Just texture) [quad !! 0, quad !! 1, quad !! 2, quad !! 1, quad !! 2, quad !! 3]
 where
  uvOrigin = FPoint 0 0
  plainWhite = rgbF 255 255 255
