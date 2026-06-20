{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

module Entity.Mesh.Format.Obj.Types where

import Control.Exception
import Data.Foldable qualified as Foldable
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector.Generic qualified as V
import Data.Vector.Generic.Mutable qualified as MV
import Data.Vector.Strict (Vector)
import Entity.Camera.Camera
import Entity.Mesh.Common
import Entity.Mesh.Format.TGA.Parser
import Entity.Mesh.Mesh
import Geomancy.IVec3
import Renderer.Common
import Renderer.Shader
import Renderer.Projection
import Control.Applicative
import qualified Data.Map.Strict as Map
import Entity.Common

data ObjError = ImbalancedFace | InvalidIndex
  deriving stock (Show, Eq)
  deriving anyclass (Exception)

type ObjFace = Face ObjFaceVertInformation

type ObjFaceVertIndex = Int

data ObjFaceVertInformation = ObjFaceVertInformation
  { faceVertIndex :: Int,
    faceVertTexIndex :: Maybe Int,
    faceVertNormIndex :: Maybe Int
  }
  deriving (Show)

data ObjFile = ObjFile
  { objFilename :: FilePath,
    objTransform :: ModelSpaceTransform,
    objAlbedoTextureFile :: Maybe DiffuseTGAFile,
    objNormalTextureFile :: Maybe NormalTGAFile,
    objSpecularTextureFile :: Maybe SpecularTGAFile,
    objVertices :: VertexList,
    objTextures :: TextureCoordList,
    objNormals :: NormalList,
    objFaces :: FaceGroups,
    objSmoothState :: SmoothGroup
  }
  deriving (Show)

type SmoothGroup = Int

type FaceGroups = Map Text (SmoothGroup, Vector ObjFace)

instance Meshable ObjFile where
  toMeshInfo ObjFile{..} =
    MeshInfo
      { meshName = T.pack $ objFilename,
        meshTransform = objTransform,
        meshVertices = calcVertices,
        meshFaceIndices = faceIndices
      }
    where
      calcVertices =
        (foldl' . foldl' . foldl') vListUpdate objVertices (snd <$> objFaces)
      vListUpdate l faceInfo@(faceVertIndex -> vix) =
        V.modify (\vec -> MV.unsafeWrite vec (vix - 1) newVertex) l
        where
          newVertex =
            getVirtFromObjInfo objVertices objTextures objNormals faceInfo
      faceIndices = (foldl' . foldr) mkFaceVec V.empty (snd <$> objFaces)
      mkFaceVec face acc =
        ( V.unfoldr
            triangulate
            (fmap (subtract 1 . fromIntegral . faceVertIndex) . Foldable.toList $ face)
        )
          V.++ acc
      triangulate vs@(v0 : v1 : v2 : _) =
        Just (ivec3 v0 v1 v2, drop 1 vs)
      triangulate _ = Nothing

  loadMesh f@ObjFile{..} = pure (BaseMesh . toMeshInfo $ f)
  
  loadTexturedMesh f@ObjFile{..} = 
    TexturedMesh 
    <$> (pure $ toMeshInfo f) 
    <*> mapM openTexture objAlbedoTextureFile
    <*> mapM openTexture objNormalTextureFile
    <*> mapM openTexture objSpecularTextureFile

  modifyMesh f objFile = objFile {objTransform = f `compose` (objTransform objFile) } 

newObj ::
  FilePath ->
  Maybe DiffuseTGAFile ->
  Maybe NormalTGAFile ->
  Maybe SpecularTGAFile ->
  ObjFile
newObj fn albedoFile normalFile specularFile =
  ObjFile
    { objFilename = fn,
      objTransform = noTransform,
      objAlbedoTextureFile = albedoFile,
      objNormalTextureFile = normalFile,
      objSpecularTextureFile = specularFile,
      objVertices = V.empty,
      objTextures = V.empty,
      objNormals = V.empty,
      objFaces = Map.empty,
      objSmoothState = 0
    }

getObjViewFaces :: ModelSpaceTransform -> CameraTransform -> VertexProcessingShader -> ObjFile -> [[ViewSpace]]
getObjViewFaces modelTransform camera shader obj =
  let allVerts = Foldable.foldMap' (fmap (objVertShaderPipeline shader modelTransform camera obj) . V.toList . snd) (objFaces obj)
      finalMesh = invokeMeshShader shader $! allVerts
   in finalMesh

getVirtFromObjInfo :: VertexList -> TextureCoordList -> NormalList -> ObjFaceVertInformation -> Vertex
getVirtFromObjInfo vs ts ns (ObjFaceVertInformation vix mTix mNix) =
  Vertex pos vCol newNorm newTex
  where
    newTex = liftA2 (V.!) (pure ts) ((subtract 1) <$> mTix) <|> vTex
    newNorm = liftA2 (V.!) (pure ns) ((subtract 1) <$> mNix) <|> vNorm
    Vertex pos vCol vNorm vTex = vs V.! (vix - 1)

objVertShaderPipeline :: VertexProcessingShader -> ModelSpaceTransform -> CameraTransform -> ObjFile -> Face ObjFaceVertInformation -> [ViewSpace]
objVertShaderPipeline s modelTransform camera obj face@(Face _ _ _ _) =
  let vs = objVertices obj
      ts = objTextures obj
      ns = objNormals obj
      faceVertices =
        foldr
          ( (:)
              . invokeVertShader s
              . toViewSpace camera
              . toModelView modelTransform
              . getVirtFromObjInfo vs ts ns
          )
          []
          $ face
      !postPrim = invokePrimShader s faceVertices
   in postPrim