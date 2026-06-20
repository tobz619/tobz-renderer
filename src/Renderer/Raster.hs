{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Renderer.Raster where

import Control.Concurrent.Async
import Control.Monad (when)
import Control.Parallel.Strategies
import Data.Foldable (forM_)
import Data.List hiding (transpose)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as MVS
import Entity.Common
import Entity.Mesh.Common
import Entity.Mesh.Format.TGA.TGA
import Entity.Mesh.Mesh
import GHC.Generics (Generic)
import Geomancy
import Geomancy.Mat4
import Geomancy.Vec4 hiding (normalize)
import Materials.Properties.Generic.Types
import Renderer.Common
import Renderer.Projection
import Renderer.Shader
import Entity.Camera.Camera

type Boundary = (Int, Int, Int, Int)

type TileIx = Int

type TileIndices = [TileIx]

rasterBoundingBox :: [IVec2] -> Boundary
rasterBoundingBox verts =
  let first = maybe (0, 0, 0, 0) (\(WithIVec2 (fromIntegral -> a) (fromIntegral -> b), _) -> (a, b, a, b)) $ uncons verts
      tester (WithIVec2 !(fromIntegral -> x) !(fromIntegral -> y)) (!minX, !minY, !maxX, !maxY) =
        (min x minX, min y minY, max x maxX, max y maxY)
   in foldr tester first verts

signedTriangle :: Int -> Int -> Int -> Int -> Int -> Int -> Float
signedTriangle ax' ay' bx' by' cx' cy' =
  0.5 * (fromIntegral $ (by' - ay') * (bx' + ax') + (cy' - by') * (cx' + bx') + (ay' - cy') * (ax' + cx'))

{-# INLINE interpolateCols #-}
interpolateCols :: Float -> VertexColour -> Float -> VertexColour -> Float -> VertexColour -> VertexColour
interpolateCols
  !alpha
  (VertexColour !r0 !g0 !b0 !a0)
  !beta
  (VertexColour !r1 !g1 !b1 !a1)
  !gamma
  (VertexColour !r2 !g2 !b2 !a2) =
    VertexColour
      (round $ (alpha * fromIntegral r0) + (beta * fromIntegral r1) + (gamma * fromIntegral r2))
      (round $ (alpha * fromIntegral g0) + (beta * fromIntegral g1) + (gamma * fromIntegral g2))
      (round $ (alpha * fromIntegral b0) + (beta * fromIntegral b1) + (gamma * fromIntegral b2))
      (round $ (alpha * fromIntegral a0) + (beta * fromIntegral a1) + (gamma * fromIntegral a2))

rasterizeFragment ::
  [ViewSpace] ->
  Projection a ->
  Dimensions ->
  Float ->
  MVS.IOVector VertexPosition ->
  MVS.IOVector (Packed' VertexColour) ->
  MVS.IOVector VertexNormal ->
  IO ()
rasterizeFragment viewverts projection dims thick posBuffer colBuffer normBuffer =
  mapConcurrently_ id $ unfoldr g viewverts
  where
    g vs'@(v0 : v1 : v2 : _) =
      let frags = genFragments (Tri v0 v1 v2) thick projection dims
       in Just (rasterWithColour frags posBuffer normBuffer colBuffer, drop 1 vs')
    g _ = Nothing

rasterizeTexturedFragment ::
  [ViewSpace] ->
  Projection a ->
  Dimensions ->
  Float ->
  MVS.IOVector VertexPosition ->
  MVS.IOVector (Packed' VertexColour) ->
  MVS.IOVector VertexNormal ->
  Maybe DiffuseTextureData ->
  Maybe NormalTextureData ->
  Maybe SpecularTextureData ->
  IO ()
rasterizeTexturedFragment viewverts projection dims thick posBuffer colBuffer normBuffer colTex normTex specTex =
  mapConcurrently_ id $! unfoldr g viewverts
  where
    g vs'@(!v0 : !v1 : !v2 : _) =
      let frags = genFragments (Tri v0 v1 v2) thick projection dims
       in Just (rasterWithTexture frags posBuffer normBuffer colBuffer colTex normTex specTex, drop 1 vs')
    g _ = Nothing

inverse22 :: Float -> Float -> Float -> Float -> Vec4
inverse22 a b c d
  | dete == 0 = zeroVector
  | otherwise = vec4 (d / dete) (-b / dete) (-c / dete) (a / dete)
  where
    dete = a * d - b * c

genFragments :: Face ViewSpace -> Float -> Projection a -> Dimensions -> [(Int, Vertex, TangentSpaceMatrixMap)]
genFragments
  (Face !va@(ViewSpace !(Vertex !posa !aCol !aNorm !aTex)) !vb@(ViewSpace !(Vertex !posb !bCol !bNorm !bTex)) !vc@(ViewSpace !(Vertex !posc !cCol !cNorm !cTex)) _)
  !thick
  !projection
  dims@(Dimensions !w _) =
    let verts = fromMaybe [] $ mapM (fmap (toPixel dims) . toProjection projection) [va, vb, vc]
        e0@(WithVec4 e00 e01 e02 e03) = flip fromVec3 1 $ posb - posa
        e1@(WithVec4 e10 e11 e12 e13) = flip fromVec3 1 $ posc - posa
        u0@(WithVec2 u00 u01) = getUTex bTex aTex
        u1@(WithVec2 u10 u11) = getUTex cTex aTex
        getUTex b' a' = maybe (vec2 0 0) (\(WithVec3 u v _) -> vec2 u v) $ liftA2 (-) b' a'
        uVec =
          let (WithVec4 u00v u01v u10v u11v) = inverse22 u00 u01 u10 u11
           in rowMajor @Mat4
                u00v u01v 0 0
                u10v u11v 0 0
                0    0    0 0
                0    0    0 0
        eVec =
          rowMajor @Mat4
            e00 e01 e02 e03
            e10 e11 e12 e13
            0 0 0 0
            0 0 0 0
        (t0@[t00, t01, t02, t03] : t1@[t10, t11, t12, t13] : _) = toListRowMajor2d $ uVec !*! eVec
        WithVec4 nt00 nt01 nt02 nt03 = normalize $ vec4 t00 t01 t02 t03
        WithVec4 nt10 nt11 nt12 nt13 = normalize $ vec4 t10 t11 t12 t13
     in [ (ix, (Vertex newPos newCol newNorm newTex), dVec)
        | let (!minX, !minY, !maxX, !maxY) = rasterBoundingBox verts''
              verts''@[WithIVec2 ax ay, WithIVec2 bx by, WithIVec2 cx cy] = verts,
          !x <- [minX .. maxX],
          !y <- [minY .. maxY],
          let !ix = getIndex w (ivec2 (fromIntegral x) (fromIntegral y))
              !alpha = signedTriangle x y (fromIntegral bx) (fromIntegral by) (fromIntegral cx) (fromIntegral cy) / totalArea :: Float
              !beta = signedTriangle x y (fromIntegral cx) (fromIntegral cy) (fromIntegral ax) (fromIntegral ay) / totalArea :: Float
              !gamma = signedTriangle x y (fromIntegral ax) (fromIntegral ay) (fromIntegral bx) (fromIntegral by) / totalArea :: Float
              !totalArea = signedTriangle (fromIntegral ax) (fromIntegral ay) (fromIntegral bx) (fromIntegral by) (fromIntegral cx) (fromIntegral cy)
              !newPos = interpolateVecs posa posb posc
              WithVec4 n0 n1 n2 n3 = maybe zeroVector (normalize . flip fromVec3 0) newNorm
              newCol = interpolateCols <$> pure alpha <*> aCol <*> pure beta <*> bCol <*> pure gamma <*> cCol
              -- dVec = vec4 (normalize t0) (normalize t1) (maybe (vec4 0 0 0 0) (normalize . flip fromVec3 0) (newNorm)) (vec4 0 0 0 1)
              dVec =
                colMajor @Mat4
                  nt00 nt01 nt02 nt03
                  nt10 nt11 nt12 nt13
                  n0 n1 n2 n3
                  0 0 0 1
              newNorm =
                interpolateVecs <$> aNorm <*> bNorm <*> cNorm
              newTex = interpolateVecs <$> aTex <*> bTex <*> cTex
              interpolateVecs !a !b !c = alpha *^ a + beta *^ b + gamma *^ c,
          all (>= 0) [alpha, beta, gamma],
          any (<= (max (min thick 1) 0)) [alpha, beta, gamma]
        ]

writeColourBufferFromTexture :: Int -> Maybe (Vec3) -> DiffuseTextureData -> MVS.IOVector (Packed' VertexColour) -> IO ()
writeColourBufferFromTexture ix vTex (DiffuseTGA tgaFile) cB =
  let !tW = tgaImageWidth . tgaImageSpec . tgaFileHeader $ tgaFile
      !tH = tgaImageHeight . tgaImageSpec . tgaFileHeader $ tgaFile
      !tD = tgaImageData $ tgaFile
      WithVec3 u v _ = fromMaybe (vec3 0 0 0) $ vTex
      !col = pack' @VertexColour $! sampleTexture u v tW tH tD
   in MVS.unsafeWrite cB ix col
writeColourBufferFromTexture ix vTex DiffuseProcedural cB =
  error "TODO"

writeNormalBufferFromTexture :: Int -> Maybe VertexNormal -> NormalTextureData -> TangentSpaceMatrixMap -> MVS.IOVector (VertexNormal) -> IO ()
writeNormalBufferFromTexture ix vTex (NormalTGA tgaFile) tangentSpaceMatrixMap nB =
  let tW = tgaImageWidth . tgaImageSpec . tgaFileHeader $ tgaFile
      tH = tgaImageHeight . tgaImageSpec . tgaFileHeader $ tgaFile
      tD = tgaImageData $ tgaFile
      WithVec3 u v _ = fromMaybe (vec3 0 0 0) $ vTex
      (VertexColour r g b _) = sampleTexture u v tW tH tD
      normalize8Bit val = 2 * (fromIntegral val / 255) - 1
      !newNorm =
        let normalised = flip fromVec3 0 $! vec3 (normalize8Bit r) (normalize8Bit g) (normalize8Bit b)
            !transposed = transpose tangentSpaceMatrixMap
            !res = transposed !* normalised
         in res
   in MVS.unsafeWrite nB ix $! toV3 newNorm
  where
    toV3 (WithVec4 x y z _) = vec3 x y z
writeNormalBufferFromTexture ix vTex NormalProcedural tangentSpaceMatrixMap nB =
  error "TODO"

writeColourBufferFromColour ix vCol cB =
  let col = pack' $ fromMaybe defAlbColour $ vCol
   in MVS.unsafeWrite cB ix col

writeNormalBuffer :: Int -> Maybe VertexNormal -> MVS.IOVector VertexNormal -> IO ()
writeNormalBuffer ix vNorm nB =
  let n = fromMaybe 0 vNorm
   in MVS.unsafeWrite nB ix n

updateWithZUpdate ix pos pB act = do
  cur <- MVS.read pB ix
  when (getZ pos < getZ cur) $ MVS.write pB ix pos >> act

rasterWithTexture ::
  (Foldable t) =>
  t
    ( Int,
      Vertex,
      TangentSpaceMatrixMap
    ) ->
  MVS.IOVector VertexPosition ->
  MVS.IOVector VertexNormal ->
  MVS.IOVector (Packed' VertexColour) ->
  Maybe DiffuseTextureData ->
  Maybe NormalTextureData ->
  Maybe SpecularTextureData ->
  IO ()
rasterWithTexture inps pB nB cB mColTex mNormTex _mSpecTex =
  forM_ inps $ \(ix, (Vertex p mC mN mT), tangentSpaceMatrixMap) -> do
    updateWithZUpdate ix p pB $ do
      maybe (writeNormalBuffer ix mN nB) (\normTex -> writeNormalBufferFromTexture ix mT normTex tangentSpaceMatrixMap nB) mNormTex :: IO ()
      maybe (writeColourBufferFromColour ix mC cB) (\colTex -> writeColourBufferFromTexture ix mT colTex cB) mColTex :: IO ()

rasterWithColour ::
  (Foldable t) =>
  t
    ( Int,
      Vertex,
      TangentSpaceMatrixMap
    ) ->
  MVS.IOVector VertexPosition ->
  MVS.IOVector VertexNormal ->
  MVS.IOVector (Packed' VertexColour) ->
  IO ()
rasterWithColour inps pB nB cB =
  forM_ inps $ \(ix, (Vertex p mC mN _), _) -> do
    updateWithZUpdate ix p pB $ do
      writeNormalBuffer ix mN nB
      writeColourBufferFromColour ix mC cB :: IO ()

renderTile ::
  Dimensions ->
  Int ->
  Int ->
  Int ->
  (Int -> FragmentShaderOutput) ->
  MVS.IOVector (Packed' CanvasColour) ->
  IO ()
renderTile (Dimensions !w !h) !tileSize !offsetX !offsetY fragShader c = do
  let endX = min (offsetX + tileSize) (fromIntegral w)
      endY = min (offsetY + tileSize) (fromIntegral h)

  forM_ [offsetY .. endY - 1] $ \y ->
    forM_ [offsetX .. endX - 1] $ \x -> do
      let !ix = getIndex w (ivec2 (fromIntegral x) (fromIntegral y))
          !out = invokeFragmentShader (fragShader ix)
      MVS.unsafeWrite c ix out :: IO ()

genBins :: Int -> Dimensions -> Map.Map BinInfo [a]
genBins tileSize (Dimensions w h) =
  Map.fromList
    [ (BinInfo offX offY, [])
    | offX <- [0, min tileSize (fromIntegral w) .. fromIntegral w - 1],
      offY <- [0, min tileSize (fromIntegral h) .. fromIntegral h - 1]
    ]

renderAllTiles ::
  [BinInfo] ->
  Int ->
  Dimensions ->
  (Int -> FragmentShaderOutput) ->
  VS.Vector (Packed' CanvasColour) ->
  IO (VS.Vector (Packed' CanvasColour))
renderAllTiles binList tileSize dims fragShader canv = do
  c <- VS.thaw canv
  mapConcurrently_ (\(BinInfo !x' !y') -> renderTile dims tileSize x' y' fragShader c) binList
  VS.freeze c

data BinInfo = BinInfo !Int !Int
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData)

binFrag :: Projection a -> Dimensions -> Int -> Map BinInfo [[ViewSpace]] -> [ViewSpace] -> Map.Map BinInfo [[ViewSpace]]
binFrag projection dims tileSize primBins verts = foldl' intoBin primBins (fmap toV2 $! verts)
  where
    binsList = Map.keys primBins
    toV2 vert = fmap (toPixel dims) . toProjection projection $! vert
    intoBin destMap Nothing = destMap
    intoBin destMap (Just !vert) = snd $ foldr (testBin vert) (False, destMap) binsList
    testBin (WithIVec2 !(fromIntegral -> x) !(fromIntegral -> y)) bin@(BinInfo binX binY) (!incomplete, !mp)
      | not incomplete && x >= binX && x < (binX + tileSize) && y >= binY && y < (binY + tileSize) =
          (True, Map.alter (Just . maybe ([verts]) ((verts :))) bin mp)
      | otherwise = (incomplete, mp)

{-# INLINE rasterizeFragments' #-}
rasterizeFragments' tileSize bins viewverts projection dims thick pB cB nB = do
  let newBins = Map.unionsWith (++) $ parMap rdeepseq (\x -> binFrag projection dims tileSize bins x) viewverts
  mapConcurrently_ (\vvList -> mapConcurrently_ (\vList -> rasterizeFragment vList projection dims thick pB cB nB) vvList) $! newBins


rasterizeTextureFragments' ::
  Int ->
  Map BinInfo [[ViewSpace]] ->
  [[ViewSpace]] ->
  Projection a ->
  Dimensions ->
  Float ->
  MVS.IOVector VertexPosition ->
  MVS.IOVector (Packed' VertexColour) ->
  MVS.IOVector VertexNormal ->
  Maybe DiffuseTextureData ->
  Maybe NormalTextureData ->
  Maybe SpecularTextureData ->
  IO ()
rasterizeTextureFragments' tileSize bins viewverts projection dims thick pB cB nB colTex normTex specTex = do
  let newBins = Map.unionsWith (flip (++)) $ parMap rdeepseq (\x -> binFrag projection dims tileSize bins x) viewverts
  mapConcurrently_ (\vvList -> mapConcurrently_ (\vList -> rasterizeTexturedFragment vList projection dims thick pB cB nB colTex normTex specTex) vvList) $! newBins
{-# INLINE rasterizeTextureFragments' #-}

getZ (WithVec3 _ _ z) = z


meshFillBuffers :: 
  Int 
  -> Map BinInfo [[ViewSpace]] 
  -> ModelSpaceTransform 
  -> Projection a 
  -> Dimensions 
  -> CameraTransform 
  -> VertexProcessingShader 
  -> Float 
  -> MVS.IOVector VertexPosition 
  -> MVS.IOVector (Packed' VertexColour) 
  -> MVS.IOVector VertexNormal 
  -> Mesh 
  -> IO ()
meshFillBuffers 
  ts 
  bins 
  modelTrans 
  proj 
  dims 
  camera 
  shader 
  thick
  posBuffer 
  colBuffer 
  normBuffer 
  mesh = 
    let !viewFaces = meshShaderPipeline shader ((meshTransform . meshInfo) mesh `compose` modelTrans) camera mesh
    in case mesh of
    TexturedMesh _info mDiffuse mNormal mSpecular -> rasterizeTextureFragments' ts bins viewFaces proj dims thick posBuffer colBuffer normBuffer mDiffuse mNormal mSpecular
    BaseMesh _info -> rasterizeFragments' ts bins viewFaces proj dims thick posBuffer colBuffer normBuffer
    

meshesFillBuffers
  ts 
  bins 
  modelTrans 
  proj 
  dims 
  camera 
  shader 
  thick
  posBuffer 
  colBuffer 
  normBuffer 
  meshes  =
    foldMap (meshFillBuffers ts bins modelTrans proj dims camera shader thick posBuffer colBuffer normBuffer) meshes