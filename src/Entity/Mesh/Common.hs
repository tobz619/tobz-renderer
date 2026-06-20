{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE RecordWildCards #-}

module Entity.Mesh.Common where

import Control.Parallel.Strategies (NFData)
import Data.Vector.Strict(Vector)
import Debug.Trace qualified as Debug
import Entity.Common
import GHC.Generics (Generic)
import Geomancy
import Materials.Properties.Generic.Types
import Materials.Properties.Types
import Control.Parallel
import Geomancy.Mat4
import qualified Data.Vector.Strict as V
import qualified Data.Foldable as Foldable

type FaceIndices = IVec3

type Normal = Vec3

type Tangent = Vec3

type TextureCoord = Vec3

type VertexPosition = Vec3

type VertexNormal = Vec3

type TangentSpaceMatrixMap = Mat4

newtype Shininess = Shininess {getShininess :: Float}

data VertexColour = VertexColour
  { r :: !(Field 'R 8),
    g :: !(Field 'G 8),
    b :: !(Field 'B 8),
    a :: !(Field 'A 8)
  }
  deriving (Show, Generic)
  deriving (HasBitStructureRep) via GenericBitStructure VertexColour
  deriving anyclass (NFData)

data Vertex = Vertex
  { getVertexPosition :: !VertexPosition,
    getVertexColour :: !(Maybe VertexColour),
    getVertexNormal :: !(Maybe VertexNormal),
    getVertexTextureCoord :: !(Maybe (Vec3))
  }
  deriving (Show, Generic)
  deriving anyclass (NFData)

type VertexList = Vector Vertex
type NormalList = Vector Normal
type TextureCoordList = Vector TextureCoord

newtype ModelSpaceTransform = ModelSpaceTransform Mat4
  deriving newtype (Show, ComposeTransform)

newtype DiffuseTGAFile = DiffuseTGAFile FilePath
  deriving newtype (Show)
newtype NormalTGAFile = NormalTGAFile FilePath
  deriving newtype (Show)
newtype SpecularTGAFile = SpecularTGAFile FilePath
  deriving newtype (Show)

data ModelScale = ModelScale !Float !Float !Float

data ModelTranslate = ModelTranslate !Float !Float !Float

data ModelRotate = ModelRotate !Float !Float !Float

modelOptions :: ModelScale -> ModelTranslate -> ModelRotate -> ModelSpaceTransform
modelOptions mst mtt mrt =
  modelTranslateTransform mtt
    `compose` modelScaleTransform mst
    `compose` modelRotateTransform mrt

modelScaleTransform :: ModelScale -> ModelSpaceTransform
modelScaleTransform (ModelScale sx sy sz) =
  ModelSpaceTransform $
    colMajor
      sx 0 0 0
      0 sy 0 0
      0 0 sz 0
      0 0 0 1

modelTranslateTransform :: ModelTranslate -> ModelSpaceTransform
modelTranslateTransform (ModelTranslate tx ty tz) =
  ModelSpaceTransform $
    colMajor
      1 0 0 tx
      0 1 0 ty
      0 0 1 tz
      0 0 0 1

modelRotateTransform :: ModelRotate -> ModelSpaceTransform
modelRotateTransform (ModelRotate rx ry rz) =
  let cos' d = cos (d * pi / 180)
      sin' d = sin (d * pi / 180)
      xRotate =
        colMajor
          1 0 0 0
          0 (cos' rx) (-sin' rx) 0
          0 (sin' rx) (cos' rx) 0
          0 0 0 1
      yRotate =
        colMajor
          (cos' ry) 0 (sin' ry) 0
          0 1 0 0
          (-sin' ry) 0 (cos' ry) 0
          0 0 0 1
      zRotate =
        colMajor
          (cos' rz) (-sin' rz) 0 0
          (sin' rz) (cos' rz) 0 0
          0 0 1 0
          0 0 0 1
   in ModelSpaceTransform $ xRotate !*! zRotate !*! yRotate

noRotate, noScale, noTranslate :: ModelSpaceTransform
noRotate = modelRotateTransform (ModelRotate 0 0 0)
noTranslate = modelTranslateTransform (ModelTranslate 0 0 0)
noScale = modelScaleTransform (ModelScale 1 1 1)

scalarScale :: Float -> ModelScale
scalarScale v = (ModelScale v v v)

data Face a = Face a a a [a]
  deriving (Show, Functor, Foldable, Traversable)

pattern Tri :: a -> a -> a -> Face a
pattern Tri a b c = Face a b c []

pattern Quad :: a -> a -> a -> a -> Face a
pattern Quad o1 o2 o3 o4 = Face o1 o2 o3 [o4]

faceToVector :: Face a -> Vector a
faceToVector face =
  V.fromList (Foldable.toList face)


applyVertexTransform :: Mat4 -> Vertex -> Vertex
applyVertexTransform !trans (Vertex !verts !col !vNorm vTex) =
  let !newPos = (toV3 $! trans !* mkPoint verts) 
      !newNorm = (toV3 . ((inverse. transpose) trans !*) . mkVector <$> vNorm)
   in
  Vertex
    newPos
    col
    newNorm
    vTex
  where
    mkPoint v = withVec3 v (\x y z -> vec4 x y z 1) 
    mkVector v = withVec3 v (\x y z -> vec4 x y z 0)
    toV3 !(WithVec4 !x !y !z _) = vec3 x y z

-- tracer = Debug.traceWith $ ((("Before: " ++ show vNorm ++ " | After: ") ++) . show)