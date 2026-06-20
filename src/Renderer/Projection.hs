{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# LANGUAGE ViewPatterns #-}

module Renderer.Projection where

import Debug.Trace qualified as Debug
import Entity.Camera.Camera
import Entity.Mesh.Common
import Renderer.Common
import Geomancy.Mat4
import Geomancy.Vec3
import Geomancy.Vec4
import Geomancy.IVec2
import Entity.Common

data ProjectionMode = Orthographic | Perspective

type Projection (p :: ProjectionMode) = Mat4

type RawVertex = Vertex

projectOrtho :: Float -> Float -> Float -> Float -> Float -> Float -> Projection Orthographic
projectOrtho left right bottom top near far =
  let scaleX = 2 / (right - left)
      scaleY = 2 / (top - bottom)
      scaleZ = 2 / (far - near)
      midX = 0.5 * (left + right)
      midY = 0.5 * (bottom + top)
      midZ = 0.5 * (near + far)
   in colMajor
        (-scaleX) 0 0 (scaleX * (-midX))
        0 (-scaleY) 0 (scaleY * (-midY))
        0 0 (-scaleZ) (-scaleZ * (-midZ))
        0 0 0 1

newOrthoProjection :: Float -> Float -> Projection Orthographic
newOrthoProjection near far = projectOrtho (-1) 1 (-1) 1 near far

projectFrustrum :: Float -> Float -> Float -> Float -> Float -> Float -> Projection Perspective
projectFrustrum left right bottom top near far =
  let midX = 0.5 * (left + right)
      midY = 0.5 * (bottom + top)
      scaleX = 2 / (right - left)
      scaleY = 2 / (top - bottom)
      c1 = (near + far) / (far - near)
      c2 = 2 * near * far / (near - far)
   in (colMajor
        scaleX 0 0 0
        0 scaleY 0 0
        0 0 1 0
        0 0 0 1)
        !*! (colMajor
          1 0 0 0
          0 1 0 0
          0 0 c1 c2
          0 0 (-1) 0)
        !*! (colMajor
          near 0 0 (-midX)
          0 near 0 (-midY)
          0 0 1 0
          0 0 0 1)

newFrustrumProjection :: Float -> Float -> Float -> Projection Perspective
newFrustrumProjection aspect near far = projectFrustrum (-1 * aspect) (1 * aspect) (-1) 1 near far

projectPerspective :: Float -> Float -> Float -> Float -> Projection Perspective
projectPerspective fovY aspect nearZ farZ =
  let top = nearZ * tan (0.5 * (fovY * pi / 180))
      bottom = -top
      right = aspect * top
      left = -right
   in Debug.traceShow [left, right, bottom, top, nearZ, farZ] $ projectFrustrum left right bottom top nearZ farZ

projectFrustrumViaPerspective :: Float -> Float -> Float -> Float -> Float -> Float -> Projection Perspective
projectFrustrumViaPerspective l r t b n f =
  let fovY = 2 * ((pi / 180) * atan2 t n)
      aspect = if -l == r && t == -b then r / t else t / r
   in projectPerspective aspect fovY n f

toModelView :: ModelSpaceTransform -> RawVertex -> WorldSpace
toModelView (ModelSpaceTransform ops) vtx =
  let transformed = applyVertexTransform ops vtx
   in WorldSpace $! transformed

pointIsVisible :: ProjectionSpace -> Bool
pointIsVisible = tester . getVertexPosition . getProjectionSpaceVertex
  where
    tester (WithVec3 x y z) = all ((< 1) . abs) [x, y, z]

toScreenSpace :: Dimensions -> ProjectionSpace -> FragmentInfo
toScreenSpace (Dimensions w h) (ProjectionSpace (Vertex verts@(WithVec3 _ _ z) col vertNorm _)) =
  FragmentInfo (toV2 $ screenTransform !* flip fromVec3 1 verts) z vertNorm col
  where
    toV2 (WithVec4 (round -> x') (round -> y') _ _) = ivec2 x' y'
    screenTransform =
      let halfWidth = (0.5 * fromIntegral w - 1)
          halfHeight = (0.5 * fromIntegral h - 1)
       in colMajor
            1 0 0 halfWidth
            0 1 0 halfHeight
            0 0 1 0
            0 0 0 1
            !*! colMajor
              halfWidth 0 0 0
              0 halfHeight 0 0
              0 0 1 0
              0 0 0 1

toPixel :: Dimensions -> ProjectionSpace -> IVec2
toPixel (Dimensions w h) (ProjectionSpace (Vertex !verts _ _ _)) =
  toOutput $! transformed
  where
    toOutput (WithVec4 (round -> x') (round -> y') _ _) = ivec2 x' y'
    screenTransform =
      let halfWidth = (0.5 * fromIntegral w - 1)
          halfHeight = (0.5 * fromIntegral h - 1)
          !res =
            colMajor
              1 0 0 halfWidth
              0 1 0 halfHeight
              0 0 1 0
              0 0 0 1
              !*! colMajor
                halfWidth 0 0 0
                0 halfHeight 0 0
                0 0 1 0
                0 0 0 1
       in res
    !transformed = screenTransform !* flip fromVec3 1 verts

toProjection :: Projection a -> ViewSpace -> Maybe ProjectionSpace
toProjection projection (ViewSpace (Vertex !pos col norm tex))
  | pointIsVisible out = Just $! out
  | otherwise = Nothing
  where
    !out = ProjectionSpace $! res
    (WithVec4 !x !y !z !w) = projection !* flip fromVec3 1 pos
    !res = Vertex (vec3 (x / w) (y / w) (z / w)) col norm tex

toViewSpace :: CameraTransform -> WorldSpace -> ViewSpace
toViewSpace (CameraTransform camt) (WorldSpace vtx) =
  let !transformed = applyVertexTransform camt $ vtx
   in ViewSpace $! transformed
