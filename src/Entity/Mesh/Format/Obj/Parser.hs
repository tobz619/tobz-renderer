{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# LANGUAGE RecordWildCards #-}

module Entity.Mesh.Format.Obj.Parser where

import Control.Monad (replicateM)
import Data.Either (fromRight)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Vector.Strict qualified as V
import Entity.Mesh.Common
import Entity.Mesh.Format.Lexer
import Geomancy.Vec3
import Text.Megaparsec hiding (State)
import Text.Megaparsec.Char (alphaNumChar, char, digitChar, eol, hspace, space, string, string')
import Text.Megaparsec.Char.Lexer (decimal)
import Entity.Mesh.Format.Obj.Types
import Entity.Mesh.Mesh
import qualified Debug.Trace as Debug
import Entity.Mesh.Format.TGA.Parser

parseV3 :: Parser m (Vec3)
parseV3 = do
  [x, y, z] <- replicateM 3 vFloat
  pure (vec3 x y z)

vertexParser :: Parser m Vertex
vertexParser = lexeme (char 'v') *> (Vertex <$> parseV3 <*> pure Nothing <*> pure Nothing <*> pure Nothing)

parseVertexList :: Parser m [Vertex]
parseVertexList = do
  space
  some (lexeme (try vertexParser))

textureCoordParser :: Parser m TextureCoord
textureCoordParser = do lexeme (string "vt") *> parseV3

parseTextureCoordList :: Parser m [TextureCoord]
parseTextureCoordList = do
  some (lexeme (try (textureCoordParser)))

vertexNormalParser :: Parser m Normal
vertexNormalParser = lexeme (string "vn") *> parseV3

parseNormalList :: Parser m [Normal]
parseNormalList = do
  some (lexeme vertexNormalParser)

-- pure ns

-- parseSmoothGroup :: Parser (State ObjFile) ()
parseSmoothGroup = do
  lexeme (char 's')
    *> ( lexeme (try (read @Int <$> some digitChar))
           <|> ((string "0" <|> string' "off") *> pure 0)
       )

-- pure s

groupNameParser :: Parser m [String]
groupNameParser =
  lexeme (char 'g')
    *> (someTill (hspace *> some alphaNumChar <* hspace) eol)

parseGroup :: Parser m a -> Parser m (Maybe [String], a)
parseGroup p = do
  gName <- try (optional groupNameParser)
  res <- lexeme p
  _ <- maybe (pure ()) (const $ lexeme (char 'g') *> pure ()) gName
  pure (gName, res)

objectNameParser :: Parser m String
objectNameParser = lexeme (char 'o') *> lexeme (some alphaNumChar)

faceParser :: Parser m (Maybe (Face ObjFaceVertInformation))
faceParser = do
  _ <- lexeme (char 'f')
  fs <- some (try parseObjInfo)
  if length fs < 3
    then fail "Not enough verts to make face"
    else
      let unpackVertIndex (vix, _, _) = vix
          unpackTexIndex (_, tix, _) = tix
          unpackNormIndex (_, _, nix) = nix
          vertIndices = map unpackVertIndex fs
          texIndices = map unpackTexIndex fs
          normIndices = map unpackNormIndex fs
          objVertInfo = zipWith3 ObjFaceVertInformation vertIndices texIndices normIndices
          mkFace (!f1 : !f2 : !f3 : !rest) = Just $! Face f1 f2 f3 rest
          mkFace _ = Nothing
       in pure $! mkFace objVertInfo

parseFacesIntoGroup :: FaceGroups -> Parser m FaceGroups
parseFacesIntoGroup fgs = do
  !(!a, ~(!mSmooth, !c)) <- parseGroup $ do
    !b <- optional parseSmoothGroup
    !fs <- fromMaybe [] . sequence <$> some ((try (lexeme faceParser)))
    pure $! (b, fs)
  let !textIndicies = maybe [T.empty] id (fmap T.pack <$> a)
      !smoothGroup = fromMaybe 0 mSmooth
      !newMap = foldl' nameInserter fgs textIndicies
      nameInserter mp !name = Map.alter f name mp
        where
          f Nothing = Just ((smoothGroup, V.fromList c))
          f (Just !(_, orig)) = Just ((smoothGroup, orig <> V.fromList c))
  pure $! newMap

parseObjInfo :: Parser m (Int, Maybe Int, Maybe Int)
parseObjInfo = lexeme $ do
  fInfo <- try withSlashes <|> noSlashes
  pure fInfo
  where
    parseIndex = decimal
    withSlashes =
      (,,)
        <$> parseIndex
        <*> (try (Just <$> (char '/' *> parseIndex)) <|> (char '/' *> pure Nothing))
        <*> optional (char '/' *> parseIndex)
    noSlashes = (,,) <$> parseIndex <*> pure Nothing <*> pure Nothing


objFileParser objF = do
  many
    ( (parseVertexList >>= addVertices)
        <|> (parseNormalList >>= addNormals)
        <|> (parseTextureCoordList >>= addTextures)
        <|> (parseFacesIntoGroup (objFaces objF) >>= addAdditionalMap)
    )
  where
    addVertices vs = pure $! \objFile -> objFile {objVertices = V.fromList vs <> objVertices objFile}
    addNormals ns = pure $! \objFile -> objFile {objNormals = V.fromList ns <> objNormals objFile}
    addTextures ts = pure $! \objFile -> objFile {objTextures = V.fromList ts <> objTextures objFile}
    addAdditionalMap newMap = pure $! \objFile -> objFile {objFaces = newMap}

loadObjFile ::
  FilePath ->
  Maybe DiffuseTGAFile ->
  Maybe NormalTGAFile ->
  Maybe SpecularTGAFile ->
  IO ObjFile
loadObjFile fp albedoFile normalFile specularFile = do
  let objF = newObj fp albedoFile normalFile specularFile
  contents <- T.readFile fp
  objStateFuncs <- fromRight (error "Unable to parse filecontents") <$> (runParserT (objFileParser objF) fp contents)
  !objRes <- pure $! foldr ($!) objF objStateFuncs
  let buildVertices objFile =
        V.zipWith
          (\(Vertex a b _ vTex) vNorm -> Vertex a b (Just vNorm) vTex)
          (objVertices objFile)
          (objNormals objFile)
      newVerts = buildVertices objRes
  pure $
    objRes
      { objAlbedoTextureFile = albedoFile,  
        objNormalTextureFile = normalFile,
        objSpecularTextureFile = specularFile,
        objVertices = newVerts
      }


testParse :: Maybe DiffuseTGAFile -> Maybe NormalTGAFile -> Maybe SpecularTGAFile -> IO ObjFile
testParse albedoFile normalFile specularFile =
  loadObjFile "diablo3_pose.obj" albedoFile normalFile specularFile

newtype FromStorage a = FromStorage a

instance Meshable (FromStorage ObjFile) where
  toMeshInfo (FromStorage f) = toMeshInfo f

  loadMesh (FromStorage f) = 
    BaseMesh . toMeshInfo <$> loadObjFile (objFilename f) (objAlbedoTextureFile f) (objNormalTextureFile f) (objSpecularTextureFile f)
  
  loadTexturedMesh (FromStorage f) =
    TexturedMesh 
    <$> (meshInfo <$> loadMesh (FromStorage f)) 
    <*> mapM openTexture (objAlbedoTextureFile f)
    <*> mapM openTexture (objNormalTextureFile f)
    <*> mapM openTexture (objSpecularTextureFile f)

  modifyMesh f (FromStorage m) = FromStorage $ modifyMesh f m