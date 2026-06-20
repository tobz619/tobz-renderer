{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MonoLocalBinds #-}
module Materials.Properties.BSDF where
import Entity.Mesh.Common (VertexColour)
import Materials.Properties.Common
import Materials.Properties.Types


data BSDF = BSDF {
  bsdfAmbient :: Albedo,
  bsdfDiffuse :: Specular,
  bsdfSpecular :: Specular,
  bsdfShininess :: Float
  }

calcValueUsingBound :: forall name w. (KnownU w) => Float -> Field name w
calcValueUsingBound d = round . (d *) . fromIntegral $ (maxBound :: Field name w)

calcNormalisedNegatableValueUsingBound :: forall name w. (KnownU w) => Float -> Field name w
calcNormalisedNegatableValueUsingBound d = round . (/2) . ((1 + d) *) . fromIntegral $ (maxBound :: Field name w)

brass = BSDF
  (Albedo 
    (calcValueUsingBound 0.329) 
    (calcValueUsingBound 0.223529)
    (calcValueUsingBound 0.027451)
    255  
  )

mkAlbedo r g b a = Albedo (calcValueUsingBound r) (calcValueUsingBound g) (calcValueUsingBound b) (calcValueUsingBound a)