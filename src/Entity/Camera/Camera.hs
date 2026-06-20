{-# LANGUAGE DerivingStrategies #-}

module Entity.Camera.Camera where

import Entity.Common
import Debug.Trace qualified as Debug
import Entity.Mesh.Common (Vertex)
import Geomancy.Vec3
import Geomancy.Mat4


newtype CamUpVector = CamUpVector (Vec3) -- Maps to global y axis
  deriving newtype (Show, Eq)

newtype Centre = Centre (Vec3)
  deriving newtype (Show, Eq)

data Camera = Camera
  { camPos :: Vec3,
    camU :: Vec3,
    camV :: Vec3,
    camN :: Vec3
  }
  deriving (Show, Eq)

type ViewMatrix = (Mat4)

newtype CameraTransform = CameraTransform {runCamTransform :: ViewMatrix}
  deriving newtype (Show, ComposeTransform)

basicCamera :: Vec3 -> Camera
basicCamera location = Camera location (vec3 1 0 0) (vec3 0 1 0) (vec3 0 0 1)

calcViewTransform :: Camera -> CameraTransform
calcViewTransform (Camera pos@(WithVec3 tx ty tz) u@(WithVec3 ux uy uz) v@(WithVec3 vx vy vz) n@(WithVec3 nx ny nz)) =
  CameraTransform $!
    colMajor
      ux uy uz (tx)
      vx vy vz (ty)
      nx ny nz (tz)
      0 0 0 1

cameraTranslateToOrigin :: Camera -> CameraTransform
cameraTranslateToOrigin (Camera pos u v n) = calcViewTransform $ Camera (negate $ pos) u v n

cameraLookAt :: Centre -> CamUpVector -> Camera -> CameraTransform
cameraLookAt (Centre cent) (CamUpVector up) (Camera pos _ _ _) = let
  !n' = normalize $! pos - cent
  !u' = normalize $! up `cross` n'
  !v' = normalize $! n' `cross` u'
  !newPos = vec3 (u' `dot` pos) (v' `dot` pos) (n' `dot` pos)
  !newCam = Camera newPos u' v' n'
  in calcViewTransform newCam

straightCamRotate :: Centre -> Camera -> CameraTransform
straightCamRotate cent = cameraLookAt cent (CamUpVector (vec3 0 1 0)) 

defaultCameraLocation :: Camera -> CameraTransform
defaultCameraLocation c = straightCamRotate (Centre (vec3 0 0 (-10))) c `compose` cameraTranslateToOrigin c

truckCamera' :: Float -> Camera -> CameraTransform
truckCamera' distanceX (Camera pos u v n) =
  let uScaled = u * (vec3 distanceX distanceX distanceX)
      newEye = pos + uScaled
      mkNewPos vec = -vec `dot` newEye
      newPos = vec3 (mkNewPos u) (mkNewPos v) (mkNewPos n)
   in calcViewTransform $ Camera newPos u v n

pedestalCamera' :: Float -> Camera -> CameraTransform
pedestalCamera' distanceY (Camera pos u v n) =
  let vScaled = v * (vec3 distanceY distanceY distanceY)
      newEye = pos + vScaled
      mkNewPos vec = -vec `dot` newEye
      newPos = pos + vec3 (mkNewPos u) (mkNewPos v) (mkNewPos n)
   in calcViewTransform $ Camera newPos u v n

dollyCamera' :: Float -> Camera -> CameraTransform
dollyCamera' distanceZ (Camera pos u v n) =
  let nScaled = n * (vec3 distanceZ distanceZ distanceZ)
      newEye = pos + nScaled
      mkNewPos vec = -vec `dot` newEye
      newPos = pos + vec3 (mkNewPos u) (mkNewPos v) (mkNewPos n)
   in calcViewTransform $ Camera newPos u v n

-- rotateU :: Float -> Camera -> Camera
rotateU :: Float -> Camera -> CameraTransform
rotateU degrees (Camera pos u (WithVec3 _ vy vz) (WithVec3 _ ny nz)) =
  let sinx = sin (degrees * pi / 180)
      cosx = cos (degrees * pi / 180)
      newV = vec3 0 (vy * cosx) (vz * (-cosx))
      newN = vec3 0 (ny * sinx) (nz * cosx)
   in calcViewTransform $ Camera pos u newV newN

rotateV :: Float -> Camera -> CameraTransform
rotateV degrees (Camera pos (WithVec3 ux _ uz) v (WithVec3 nx _ nz)) =
  let sinx = sin (degrees * pi / 180)
      cosx = cos (degrees * pi / 180)
      newU = vec3 (ux * cosx) 0 (uz * sinx)
      newN = vec3 (nx * (-sinx)) 0 (nz * cosx)
   in calcViewTransform $ Camera pos newU v newN

rotateN :: Float -> Camera -> CameraTransform
rotateN degrees (Camera pos (WithVec3 ux uy _) (WithVec3 vx vy _) n) =
  let sinx = sin (degrees * pi / 180)
      cosx = cos (degrees * pi / 180)
      newU = vec3 (ux * cosx) (uy * (-sinx)) 0
      newV = vec3 (vx * sinx) (vy * cosx) 0
   in calcViewTransform $ Camera pos newU newV n
