{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE TypeFamilies #-}

module Entity.Light.Light where

import Data.Vector.Storable qualified as VS
import Debug.Trace qualified as Debug
import Entity.Camera.Camera
import Entity.Mesh.Common
import GHC.Generics (Generic)
import GHC.TypeLits (Nat)
import Materials.Properties.Generic.Types
import Materials.Properties.Types
import Renderer.Common
import Renderer.Projection
import Renderer.Shader
import System.Random
import Control.Parallel
import Geomancy

type family IsVec (dim :: Nat) where
  IsVec 2 = Vec2
  IsVec 3 = Vec3

newtype WorldCoord = WorldCoord {getWorldCoord :: Vec3}

type LightLocation = WorldCoord

type Reflectance = ()

type Transparancy = ()

type Refraction = ()

type Absorption = ()

type SubsurfaceScattering = ()

type Light3D = Light 3

type Light2D = Light 2

data LightShape
  = LightRect {lightWidth :: Float, lightHeight :: Float}
  | LightCircle {lightCircRadius :: Float}

projectShape :: LightShape -> Float -> Float
projectShape (LightRect w h) dir = h * w * cos dir
projectShape (LightCircle r) dir = pi * r ** 2 * cos dir

data LightColour = LightColour
  { r :: Field 'R 8,
    g :: Field 'G 8,
    b :: Field 'B 8
  }
  deriving (Generic, Show)
  deriving (HasBitStructureRep) via GenericBitStructure LightColour

data Light (dim :: Nat)
  = PointL {lightLocation :: !LightLocation, lightColour :: !LightColour}
  | SunL {lightLocation :: !LightLocation, lightColour :: !LightColour}
  | SpotL {lightLocation :: !LightLocation, lightColour :: !LightColour, lightDirection :: !(IsVec dim), lightConeAngle :: !Float}
  | AreaL {lightLocation :: !LightLocation, lightColour :: !LightColour, lightDirection :: !(IsVec dim), lightShape :: !LightShape}

putLightInViewSpace :: CameraTransform -> WorldCoord -> Vec3
putLightInViewSpace camera (WorldCoord !pos) =
  getVertexPosition
    . getViewSpaceVertex
    . toViewSpace camera
    $! WorldSpace (Vertex pos Nothing Nothing Nothing)

diffuseFragmentShader3' :: Light 3 -> Vec3 -> Float -> Float -> Vec3 -> Packed' VertexColour -> Vec3 -> Packed' CanvasColour
diffuseFragmentShader3' ltype' lightLoc attenC1 attenC2 !pos !ogCol !vNormal =
  let !fragToLight = lightLoc - pos
      !fragNormal = normalize $! vNormal
      !cosAngle = max 0 . min 1 $ fragNormal `dot` (normalize fragToLight)
      !lightDist = norm fragToLight
      !attenuation = 1 / (1 + (attenC1 * lightDist) + (attenC2 * (lightDist ** 2)))
      normalize8Bit v = fromIntegral v / 255

      !updatedCol = case ltype' of
        (PointL _ (LightColour lr lg lb)) ->
          update @'R (round . (*) (normalize8Bit lr) . (*) cosAngle . fromIntegral)
            . update @'G (round . (*) (normalize8Bit lg) . (*) cosAngle . fromIntegral)
            . update @'B (round . (*) (normalize8Bit lb) . (*) cosAngle . fromIntegral)
            $! ogCol
        (SunL _ (LightColour lr lg lb)) ->
          update @'R (round . (*) (normalize8Bit lr) . (*) cosAngle . fromIntegral)
            . update @'G (round . (*) (normalize8Bit lg) . (*) cosAngle . fromIntegral)
            . update @'B (round . (*) (normalize8Bit lb) . (*) cosAngle . fromIntegral)
            $! ogCol
        (SpotL _ (LightColour lr lg lb) spotDir spotAngle) ->
          let !spotAngleInRadians = spotAngle * pi / 180
              !spotFactor = (normalize fragToLight) `dot` (normalize spotDir)
              !newCol =
                update @'R (round . (*) recV . (*) (normalize8Bit lr) . (*) cosAngle . fromIntegral)
                  . update @'G (round . (*) recV . (*) (normalize8Bit lg) . (*) cosAngle . fromIntegral)
                  . update @'B (round . (*) recV . (*) (normalize8Bit lb) . (*) cosAngle . fromIntegral)
                  $! ogCol
              !recV = attenuation * (1 - (1 - spotFactor) * 1/(1 - cos spotAngleInRadians))
           in newCol
        (AreaL _ _ areaDir areaShape) -> undefined -- not implemented
      !res = poke @'R (pluck @'R updatedCol)
        . poke @'G (pluck @'G updatedCol)
        . poke @'B (pluck @'B updatedCol)
        $! 0
    in res 

specularFragmentShader3' ltype' !lightLoc !modelShininess !attenC1 !attenC2 !pos !ogCol !vNormal =
  let !fragNormal = normalize $! vNormal
      !fragToLight = lightLoc - pos -- Gets vector from fragment to light source
      !toCamera = normalize $! negate pos -- Gets vector from fragment to camera
      !reflVec = normalize $! (2 * fragNormal ^* dotp) - l
        where
          !dotp = fragNormal `dot` l
          !l = normalize $! fragToLight
      !lightDist = norm fragToLight
      !attenuation = 1 / (1 + (attenC1 * lightDist) + (attenC2 * lightDist ** 2))
      !cosAngle = (** modelShininess) . max 0 . min 1 $ reflVec `dot` toCamera
      !newVCol = case ltype' of
        (PointL _ (LightColour lr lg lb)) ->
          ( update @'R (round . (*) (fromIntegral lr) . (*) attenuation . (*) cosAngle . fromIntegral)
              . update @'G (round . (*) (fromIntegral lg) . (*) attenuation . (*) cosAngle . fromIntegral)
              . update @'B (round . (*) (fromIntegral lb) . (*) attenuation . (*) cosAngle . fromIntegral)
          )
            $! (ogCol :: Packed' VertexColour)
        (SunL _ (LightColour lr lg lb)) ->
          update @'R (round . (*) attenuation . (*) cosAngle . (*) (fromIntegral lr) . fromIntegral)
            . update @'G (round . (*) attenuation . (*) cosAngle . (*) (fromIntegral lg) . fromIntegral)
            . update @'B (round . (*) attenuation . (*) cosAngle . (*) (fromIntegral lb) . fromIntegral)
            $! ogCol
        (SpotL _ (LightColour lr lg lb) spotDir spotAngle) ->
          let spotAngleInRadians = spotAngle * pi / 180
              !spotFactor = (normalize fragToLight) `dot` (normalize spotDir)
              !recV = attenuation * (1 - (1 - spotFactor) * 1/(1 - cos spotAngleInRadians))


           in update @'R (round . (*) (fromIntegral lr) . (*) recV . (*) cosAngle . fromIntegral)
                . update @'G (round . (*) (fromIntegral lg) . (*) recV . (*) cosAngle . fromIntegral)
                . update @'B (round . (*) (fromIntegral lb) . (*) recV . (*) cosAngle . fromIntegral)
                $! ogCol
        (AreaL _ _ areaDir areaShape) -> undefined -- not implemented
      !res =
        poke @'R (pluck @'R newVCol)
          . poke @'G (pluck @'G newVCol)
          . poke @'B (pluck @'B newVCol)
          $! 0 ::
          Packed' CanvasColour
   in res

ambientFragmentShader' :: Field 'R 8 -> Field 'G 8 -> Field 'B 8 -> Packed' VertexColour -> Packed' CanvasColour
ambientFragmentShader' !lr !lg !lb !ogCol =
  let normalize8Bit !v = fromIntegral v / 255
      !updatedCol =
        update @'R (round @Float . (*) (normalize8Bit lr) . fromIntegral)
          . update @'G (round @Float . (*) (normalize8Bit lg) . fromIntegral)
          . update @'B (round @Float . (*) (normalize8Bit lb) . fromIntegral)
          $! ogCol
      !res = poke @'R (pluck @'R updatedCol)
            . poke @'G (pluck @'G updatedCol)
            . poke @'B (pluck @'B updatedCol)
            $! 0
  in res 


newlightsFragmentShader ::
  (Foldable t) =>
  Field R 8 ->
  Field G 8 ->
  Field B 8 ->
  Shininess ->
  Float ->
  Float ->
  CameraTransform ->
  VS.Vector (Vec3) ->
  VS.Vector (Packed' VertexColour) ->
  VS.Vector (Vec3) ->
  VS.Vector (Packed' CanvasColour) ->
  t (Light 3) ->
  Int ->
  Packed' CanvasColour
newlightsFragmentShader !ar !ag !ab (Shininess !shin) !c1 !c2 !cam pB cB nB canv lights !ix
  | (((< maxDist) . (\(WithVec3 _ _ z) -> z) $ pos)) = foldl' applyLight ambOut lights
  | otherwise = canv VS.! ix
  where
    !pos = pB VS.! ix
    !col = cB VS.! ix
    !nor = nB VS.! ix
    ambOut = ambientFragmentShader' ar ag ab col
    applyLight = flip calcResult
    calcResult light !oldCol =
      let !lightLoc = putLightInViewSpace cam (lightLocation light)
          !sVal = specularFragmentShader3' light lightLoc shin c1 c2 pos col nor
          !dVal = diffuseFragmentShader3' light lightLoc c1 c2 pos col nor
       in 
          sVal `addPackedCanvCol` dVal `addPackedCanvCol` oldCol


calcShadow = undefined
  -- 1. Go to light's perspective
  -- 2. Front face cull vertices and record in comparison Z
  -- 3. Transform Z values to match camera
  -- 4. Compare the two Z buffers: if the value in the shadow buffer matches the view buffer then affect vertex colour by (vc * (1-attenuation)*255)