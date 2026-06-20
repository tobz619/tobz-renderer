{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms #-}

module Renderer.Shader where

import Data.Bits
import Data.Function (on)
import Data.List (mapAccumR)
import Data.Maybe (fromMaybe)
import Data.Vector.Generic qualified as V
import Debug.Trace qualified as Debug
import Entity.Mesh.Common
  ( Vertex (Vertex, getVertexNormal),
    VertexColour (VertexColour),
  )
import Entity.Mesh.Format.TGA.TGA
import Materials.Properties.Generic.Types
import Renderer.Common
  ( CanvasColour (CanvasColour),
    Dimensions (..),
    ProjectionSpace (ProjectionSpace),
    ViewSpace (..),
    addCanvCol, NormalBuffer, addPackedCanvCol,
  )
import Renderer.Projection (toProjection)
import System.Random (Random (randomR), RandomGen, StdGen)
import Data.Vector.Strict(Vector)
import Data.Word (Word16)
import Geomancy.Mat4
import Geomancy.Vec3

type VertexShader = ViewSpace -> ViewSpace

type PrimShader =
  forall f.
  (Functor f, Foldable f, Traversable f, Monoid (f ViewSpace)) =>
  f ViewSpace -> f ViewSpace

type MeshShader =
  forall t f.
  (Traversable t, Traversable f, Functor f) =>
  t (f ViewSpace) -> t (f ViewSpace)

type FragmentShaderOutput = Packed' CanvasColour

data VertexProcessingShader = VertexProcessingShader
  { getVertexShader :: VertexShader,
    getPrimShader :: PrimShader,
    getMeshShader :: MeshShader
  }

baseShader :: VertexProcessingShader
baseShader = VertexProcessingShader (id) (id) (id)

combineVertexProcessingShader :: VertexProcessingShader -> VertexProcessingShader -> VertexProcessingShader
combineVertexProcessingShader s0 s1 =
  VertexProcessingShader newV newP newM
  where
    newV v = invokeVertShader s1 . invokeVertShader s0 $ v
    newP v = invokePrimShader s1 . invokePrimShader s0 $ v
    newM v = invokeMeshShader s1 . invokeMeshShader s0 $ v

buildShader :: (Foldable t) => t VertexProcessingShader -> VertexProcessingShader
buildShader ss = foldr combineVertexProcessingShader baseShader ss

invokeVertShader :: VertexProcessingShader -> VertexShader
invokeVertShader = getVertexShader

invokePrimShader :: VertexProcessingShader -> PrimShader
invokePrimShader = getPrimShader

invokeMeshShader :: VertexProcessingShader -> MeshShader
invokeMeshShader = getMeshShader

invokeFragmentShader :: FragmentShaderOutput -> FragmentShaderOutput
invokeFragmentShader s = s

combineFragmentShader' :: Packed' CanvasColour -> Packed' CanvasColour -> Packed' CanvasColour
combineFragmentShader' s0 s1 = addPackedCanvCol res0 res1
  where
    res0 = invokeFragmentShader s1
    res1 = invokeFragmentShader s0

genCol :: (RandomGen a) => a -> (a, VertexColour)
genCol gen = (g2, VertexColour r g b 255)
  where
    (r, g0) = randomR (0, 255) gen
    (g, g1) = randomR (0, 255) g0
    (b, g2) = randomR (0, 255) g1

randomFaceColourShader :: StdGen -> VertexProcessingShader
randomFaceColourShader gen = baseShader {getMeshShader = colourFaces}
  where
    colourFaces :: MeshShader
    colourFaces vs = snd . mapAccumR colGen gen $! vs
      where
        colGen oldGen face = (newGen, fmap (toGeneratedColour newCol) face)
          where
            (newGen, newCol) = genCol oldGen
    toGeneratedColour col (ViewSpace (Vertex pos _ vnorm vTex)) = ViewSpace (Vertex pos (Just col) vnorm vTex)

flatShader :: VertexProcessingShader
flatShader =
  baseShader
    { getPrimShader =
        let averageNormals verts = fmap (toAvgNorm n) $ verts
              where
                toAvgNorm nor (ViewSpace (Vertex a b _ tex)) = ViewSpace $ Vertex a b nor tex
                n =
                  let !(!vAdded, !vLen) = foldl' adder (vec3 0 0 0, 0) verts
                      adder !(!acc, !l) v = (acc + getNormal v, l + 1)
                      getNormal !(ViewSpace (Vertex _ _ normal _)) = fromMaybe (vec3 0 0 0) normal
                   in case vLen of
                        0 -> Just vAdded
                        _ -> Just $ vAdded / vLen
         in averageNormals
    }

debugVPosShader :: Mat4 -> VertexProcessingShader
debugVPosShader projection = baseShader {getVertexShader = debugVPos}
  where
    debugVPos viewVert@(ViewSpace (Vertex pos c vNorm vTex)) =
      let (ProjectionSpace (Vertex (WithVec3 x' y' z') _ _ _)) = fromMaybe (ProjectionSpace (Vertex (vec3 0 0 0) c vNorm vTex)) . toProjection projection $ viewVert
          newLoc = VertexColour (standardise x') (standardise y') (standardise z') 255
          standardise v = round $ ((1 + v) / 2) * 255
       in ViewSpace $ Vertex pos (Just $ newLoc) vNorm vTex

debugNormVertShader :: VertexProcessingShader
debugNormVertShader = baseShader {getVertexShader = debugNorm}
  where
    debugNorm (ViewSpace (Vertex pos _ vNorm vTex)) =
      let vColFromNorm (WithVec3 x y z) = VertexColour (round $ (1 + x) * 255 / 2) (round $ (1 + y) * 255 / 2) (round $ (1 + z) * 255 / 2) 255
       in ViewSpace $ Vertex pos (vColFromNorm . normalize <$> vNorm) (vNorm) vTex


debugNormFragShader :: NormalBuffer -> Int -> Packed' CanvasColour
debugNormFragShader nB ix =
  let (WithVec3 x y z) = nB V.! ix
  in pack' $ CanvasColour (fromDecimal x) (fromDecimal y) (fromDecimal z)
    where fromDecimal val = round $ (val * 255 / 2) + 1


backFaceCullShader :: VertexProcessingShader
backFaceCullShader = baseShader {getPrimShader = cullBackFace}
  where
    cullBackFace :: PrimShader
    cullBackFace vs
      | avgBackwards = mempty
      | otherwise = vs
      where
        avgBackwards =
          let ns = traverse (getVertexNormal . getViewSpaceVertex) vs
              test v = (v `dot` vec3 0 0 (-1)) < 0
           in fromMaybe True $! fmap (test . avgs) ns
        avgs norms
          | null norms = vec3 0 0 (-1)
          | otherwise = sumNs / num
          where
            (!sumNs, !num) = foldl' adder (vec3 0 0 0, 0) norms
            adder (!s, !n) x = (x + s, n + 1)

sampleTexture :: Float -> Float -> Word16 -> Word16 -> Vector TGABitFormat -> VertexColour
sampleTexture u v texWidth texHeight texData =  
  let x' = round $ u * fromIntegral texWidth
      y' = round $ v * fromIntegral texHeight
  in 
  case texData V.! (x' + y' * fromIntegral texWidth) of
    TGA16 (RGBA5551 !b !g !r !a) ->
      VertexColour
        (fromIntegral r * fromIntegral a)
        (fromIntegral g * fromIntegral a)
        (fromIntegral b * fromIntegral a)
        (fromIntegral a * 255)
    TGA24 (BGR888 !b !g !r) ->
      VertexColour
        r
        g
        b
        255
    TGA32 (BGRA8888 !b !g !r !a) ->
      VertexColour
        r
        g
        b
        a