{-# LANGUAGE DataKinds #-}
module Entity.Point where
import Geomancy


type ScreenPoint = IVec2 

type WorldPoint = Vec3 

-- projectWorldToScreen (Dimensions w h) (V3 x y z) = 