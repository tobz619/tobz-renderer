{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

module Entity.Mesh.Mesh where

import Data.Foldable qualified as Foldable
import Data.Text (Text)
import Data.Vector.Strict (Vector)
import Data.Vector.Strict qualified as V
import Entity.Camera.Camera
import Entity.Common
import Entity.Mesh.Common
import Entity.Mesh.Format.TGA.TGA
import Geomancy.IVec3
import Geomancy.Mat4
import Geomancy.Vec3
import Renderer.Common
import Renderer.Projection
import Renderer.Shader


data MeshInfo = MeshInfo 
      { meshName :: !Text,
        meshTransform :: !ModelSpaceTransform,
        meshVertices :: !VertexList,
        meshFaceIndices :: !(Vector FaceIndices)
      }

data Mesh
  = BaseMesh {meshInfo :: MeshInfo}
  | TexturedMesh
      { meshInfo :: !MeshInfo,
        meshDiffuseTexture :: !(Maybe DiffuseTextureData),
        meshNormalTexture :: !(Maybe NormalTextureData),
        meshSpecularTexture :: !(Maybe SpecularTextureData)
      }

data DiffuseTextureData = DiffuseTGA !TGAFile | DiffuseProcedural

data NormalTextureData = NormalTGA !TGAFile | NormalProcedural

data SpecularTextureData = SpecularTGA !TGAFile | SpecularProcedural

-- data TexturedMesh =

colourList :: Vector VertexColour
colourList =
  V.fromList $
    [ VertexColour 255 0 0 255,
      VertexColour 0 255 0 255,
      VertexColour 0 0 255 255,
      VertexColour 255 255 0 255,
      VertexColour 255 0 255 255,
      VertexColour 0 255 255 255,
      VertexColour 255 255 255 255
    ]

noTransform :: ModelSpaceTransform
noTransform = ModelSpaceTransform identity

octahedron :: Mesh
octahedron =
  BaseMesh
    { meshInfo = MeshInfo { meshName = "Octahedron",
      meshTransform = noTransform,
      meshVertices =
        V.fromList
          [ Vertex (vec3 1 0 0) (colourList V.!? 0) Nothing Nothing,
            Vertex (vec3 0 1 0) (colourList V.!? 1) Nothing Nothing,
            Vertex (vec3 0 0 1) (colourList V.!? 2) Nothing Nothing,
            Vertex (vec3 (-1) 0 0) (colourList V.!? 3) Nothing Nothing,
            Vertex (vec3 0 (-1) 0) (colourList V.!? 4) Nothing Nothing,
            Vertex (vec3 0 0 (-1)) (colourList V.!? 5) Nothing Nothing
          ],
      meshFaceIndices = V.fromList [ivec3 0 1 2, ivec3 0 5 1, ivec3 0 2 4, ivec3 0 4 5, ivec3 3 2 1, ivec3 3 1 5, ivec3 3 4 2, ivec3 3 5 4]
    }}

class Meshable a where
  toMeshInfo :: a -> MeshInfo
  loadMesh :: a -> IO Mesh
  loadTexturedMesh :: a -> IO Mesh
  modifyMesh :: ModelSpaceTransform -> a -> a

meshRotateX,
  meshRotateY,
  meshRotateZ,
  meshScaleX,
  meshScaleY,
  meshScaleZ,
  meshTranslateX,
  meshTranslateY,
  meshTranslateZ ::
    Float -> ModelSpaceTransform
meshRotateX amt = modelRotateTransform (ModelRotate amt 0 0)
meshRotateY amt = modelRotateTransform (ModelRotate 0 amt 0)
meshRotateZ amt = modelRotateTransform (ModelRotate 0 0 amt)
meshScaleX amt = modelScaleTransform (ModelScale amt 1 1)
meshScaleY amt = modelScaleTransform (ModelScale 1 amt 1)
meshScaleZ amt = modelScaleTransform (ModelScale 1 1 amt)
meshTranslateX amt = modelTranslateTransform (ModelTranslate amt 0 0)
meshTranslateY amt = modelTranslateTransform (ModelTranslate 0 amt 0)
meshTranslateZ amt = modelTranslateTransform (ModelTranslate 0 0 amt)

instance Meshable MeshInfo where
  toMeshInfo = id
  loadMesh = pure . BaseMesh
  loadTexturedMesh m = pure $ TexturedMesh m Nothing Nothing Nothing
  modifyMesh f m = m {meshTransform = f `compose` (meshTransform m)}

instance Meshable Mesh where
  toMeshInfo = meshInfo
  loadMesh = pure
  loadTexturedMesh (BaseMesh m) = pure $ TexturedMesh m Nothing Nothing Nothing
  loadTexturedMesh tm = pure tm

  modifyMesh f m = m {meshInfo = modifyMesh f (meshInfo m)}

meshShaderPipeline ::
  VertexProcessingShader ->
  ModelSpaceTransform ->
  CameraTransform ->
  Mesh ->
  [[ViewSpace]]
meshShaderPipeline shader modelTransform camera (meshInfo -> info) =
  let faceVertices = fmap mkFace (meshFaceIndices info)
      !verts = meshVertices info
      mkFace (WithIVec3 !(fromIntegral -> v0) !(fromIntegral -> v1) !(fromIntegral -> v2)) =
        Face (verts V.! v0) (verts V.! v1) (verts V.! v2) []
      afterVertexShader =
        (fmap . fmap)
          ( invokeVertShader shader
              . toViewSpace camera
              . toModelView modelTransform
          )
          $ faceVertices
      afterPrimShader = invokePrimShader shader . Foldable.toList <$> V.toList afterVertexShader
      afterMeshShader = invokeMeshShader shader afterPrimShader
   in afterMeshShader
