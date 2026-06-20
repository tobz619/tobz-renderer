{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

module Renderer.Canvas where

import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO)
import Data.IORef (atomicWriteIORef, modifyIORef')
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Vector.Storable qualified as VS
import Data.Vector.Storable.Mutable qualified as MVS
import Debug.Trace qualified as Debug
import Entity.Camera.Camera
import Entity.Common
import Entity.Light.Light
import Entity.Mesh.Common
import Entity.Mesh.Format.Obj.Obj
import Entity.Mesh.Format.Obj.Parser (testParse, FromStorage (..))
import Foreign (Storable (sizeOf), Word32, castPtr, copyBytes)
import GHC.IORef
import Materials.Properties.Generic.Types
import Renderer.Common
import Renderer.Projection
import Renderer.Raster
import Renderer.Shader
import SDL qualified as SDL hiding (MVector, Vector)
import SDL.Event (Event (..), EventPayload (..), pollEvents)
import SDL.Video hiding (Vertex)
import System.Random
import Text.Megaparsec (runParserT)
import System.IO
import qualified Data.ByteString as BS
import Entity.Mesh.Format.TGA.Parser
import Text.Megaparsec.Error
import Control.Parallel
import Control.Parallel.Strategies (runEval, rpar, runEvalIO)
import Control.Concurrent.Async (concurrently)
import Data.Kind (Type)
import Entity.Mesh.Format.TGA.TGA (TGAFile)
import System.Mem (performMajorGC)
import Geomancy.Vec3
import SDL (V2(..))
import Entity.Mesh.Mesh
import Entity.Mesh.Format.Obj.Types
import Geomancy.Mat4 (identity)


pattern Black :: CanvasColour
pattern Black = CanvasColour 0 0 0

newCanvas :: Dimensions -> Canvas
newCanvas (Dimensions w h) = VS.replicate (fromIntegral w * fromIntegral h) (pack' $ CanvasColour 0xe6 0xe6 0xe6)

newBlackCanvas :: Dimensions -> Canvas
newBlackCanvas (Dimensions w h) = VS.replicate (fromIntegral w * fromIntegral h) (pack' $ Black)

newPositionBuffer :: Dimensions -> PositionBuffer
newPositionBuffer (Dimensions w h) = VS.replicate (fromIntegral w * fromIntegral h) (vec3 0 0 maxDist)

newAlbedoBuf :: Dimensions -> AlbedoBuffer
newAlbedoBuf (Dimensions w h) = VS.replicate (fromIntegral w * fromIntegral h) (pack' defAlbColour)

newNormalBuf :: Dimensions -> NormalBuffer
newNormalBuf (Dimensions w h) = VS.replicate (fromIntegral w * fromIntegral h) (vec3 0 0 0)

checkerBoard :: Dimensions -> Canvas
checkerBoard (Dimensions w h) = VS.generate (fromIntegral w * fromIntegral h) (pack' . f)
  where
    f ix
      | allEvens = CanvasColour 0xe6 0xe6 0xe6
      | otherwise = CanvasColour 0xa6 0xa6 0xa6
      where
        allEvens = (cellX + cellY) `rem` 2 == 0
        x = ix `mod` (fromIntegral w)
        y = ix `div` (fromIntegral w)
        cellX = x `div` 32
        cellY = y `div` 32

sdlWindow :: (MonadIO m) => Dimensions -> Text -> m Window
sdlWindow (Dimensions w h) name = SDL.createWindow name cfg
  where
    cfg =
      SDL.defaultWindow
        { windowResizable = True,
          windowInitialSize = V2 (fromIntegral w) (fromIntegral h)
        }

sdlRenderer :: (MonadIO m) => Window -> m Renderer
sdlRenderer wind = SDL.createRenderer wind (-1) defaultRenderer

sdlRenderTexture :: (MonadIO m) => Renderer -> Dimensions -> m Texture
sdlRenderTexture r (Dimensions w h) =
  SDL.createTexture r SDL.RGB888 TextureAccessStreaming (V2 (fromIntegral w) (fromIntegral h))

swapCanvas :: (Storable a) => Texture -> VS.Vector a -> IO ()
swapCanvas buf0 canvasVec = do
  (ptr, pitch) <- lockTexture buf0 Nothing
  VS.unsafeWith canvasVec $ \srcPtr ->
    copyBytes (castPtr ptr) srcPtr (VS.length canvasVec * (sizeOf @Word32 0))

  unlockTexture buf0


-- Thoughts: couple shaders with meshes rather than all around
canvasLoop :: IO ()
canvasLoop = do
  putStrLn "Start of program"
  SDL.initializeAll
  gen <- initStdGen
  let width = 960
      height = 540
      aspect = fromIntegral width / fromIntegral height
      dims = Dimensions width height
      (right, top, near, far) = (1, 1, 10, 20)
      tileSize = 60
      bins = genBins tileSize dims
      posBuf = newPositionBuffer dims
      albedoBuf = newAlbedoBuf dims
      normalBuf = newNormalBuf dims
      canv = newBlackCanvas dims
      diabloModel = FromStorage $
        newObj
        "diablo3_pose.obj" 
        (Just (DiffuseTGAFile "diablo3_pose_diffuse.tga")) 
        (Just (NormalTGAFile "diablo3_pose_nm_tangent.tga"))
        Nothing
      mods = modifyMesh (meshTranslateZ (-12.1) `compose` meshScaleY 0.99 )


  
  meshOct <- Debug.trace "Getting octahedron" $ (modifyMesh (meshTranslateX 1) . mods)  <$> pure meshOctahedron
  -- modelOptsRef <- newIORef $ (meshTransform . toMesh) (Debug.traceShowWith (meshTransform . toMesh) model)

  texturedDiabloModel <- Debug.trace "Loading diablo3 mesh data" $ mods <$> loadTexturedMesh diabloModel
  untexturedDiablo <- (modifyMesh (meshTranslateX (-1)) . mods) <$> loadMesh diabloModel
  modelOptsRef <- newIORef $ ModelSpaceTransform identity

  window <- sdlWindow dims "TobzRenderer"
  renderer <- sdlRenderer window
  texture <- sdlRenderTexture renderer dims
  dtIORef <- newIORef 0.0


  let camera = cameraLookAt (Centre (vec3 0 (0) (12.1))) (CamUpVector (vec3 0 1 0)) (basicCamera (vec3 (0) 0 (0)))
      -- projection = projectOrtho (-right * aspect) (right * aspect) (-top) (top) near far
      projection = projectFrustrum (-right * aspect) (right * aspect) (-top) (top) near far
      -- projection = projectPerspective 53 aspect 1 20
      thick = 1
      pointL = PointL (WorldCoord (vec3 (3) (0) (-8.5))) (LightColour 255 255 255)
      pointL' = PointL (WorldCoord (vec3 (-3) (0) (-14.0))) (LightColour 0 128 255)
      spotL = SpotL (WorldCoord (vec3 (3) (2) (-10))) (LightColour 255 255 255) (vec3 (-3) (2) (-2.1)) 22 :: Light 3 -- Y vector is upside down for lights...
      -- spotL = SpotL (WorldCoord (vec3 (0) (0) (-10))) (LightColour 255 255 255) (vec3 (0) (0) (-2.1)) 45 :: Light 3 -- Y vector is upside down for lights...
      shader =
        buildShader
          [ 
            backFaceCullShader -- Shaders execute from top to bottom, therefore cull first!
          -- debugVPosShader projection
          -- debugNormVertShader
          -- randomFaceColourShader gen
          -- flatShader

          ]
        
      -- Render thread
      renderThread mpBuf maBuf mnBuf = do
        tstart <- getCurrentTime
        dt <- readIORef dtIORef
        events <- pollEvents
        modifyIORef' modelOptsRef (`compose` modelRotateTransform (ModelRotate (0) (20 * dt) (0)))
        modelOpts <- readIORef modelOptsRef
        let quit = any (\e -> eventPayload e == QuitEvent) events
            binList = Map.keys bins
            lShader pBuf cBuf nBuf canvas =
              newlightsFragmentShader
                12
                12
                12
                (Shininess (2**31))
                0.001
                0.002
                camera
                pBuf
                cBuf
                nBuf
                canvas
                [ 
                  spotL
                  -- pointL'
                  -- pointL
                ]
            noLighting pBuf cBuf nBuf canvas = newlightsFragmentShader 255 255 255 (Shininess (2**31)) 0 0 camera pBuf cBuf nBuf canvas []

        -- meshesFillBuffers tileSize bins modelOpts projection dims camera shader thick mpBuf maBuf mnBuf [texturedDiabloModel]
        -- meshesFillBuffers tileSize bins modelOpts projection dims camera shader thick mpBuf maBuf mnBuf [texturedDiabloModel, meshOct]
        meshesFillBuffers tileSize bins modelOpts projection dims camera shader thick mpBuf maBuf mnBuf [meshOct]
        -- meshesFillBuffers tileSize bins modelOpts projection dims camera shader thick mpBuf maBuf mnBuf [untexturedDiablo, texturedDiabloModel]
        !(!outPos, !outCol, !outNorm) <- (,,) <$> VS.unsafeFreeze mpBuf <*> VS.unsafeFreeze maBuf <*> VS.unsafeFreeze mnBuf

        outCanv <- renderAllTiles binList tileSize dims (lShader outPos outCol outNorm canv) canv
        -- outCanv <- renderAllTiles binList tileSize dims (noLighting outPos outCol outNorm canv) canv
        -- outCanv <- renderAllTiles binList tileSize dims (debugNormFragShader outNorm) canv
        swapCanvas texture outCanv
        clear renderer
        copy renderer texture Nothing Nothing
        present renderer
        MVS.set mpBuf (vec3 0 0 maxDist)
        MVS.set maBuf (pack' defAlbColour)
        MVS.set mnBuf (vec3 0 0 0)
        tend <- getCurrentTime
        atomicWriteIORef dtIORef (realToFrac $ diffUTCTime tend tstart) -- ms
        putStrLn . (++) "fps: " . show . (1 /) =<< readIORef dtIORef
        performMajorGC


        unless quit (renderThread mpBuf maBuf mnBuf)

  !pB <- VS.thaw posBuf
  !aB <- VS.thaw albedoBuf
  !nB <- VS.thaw normalBuf
  putStrLn "Entering loop"
  renderThread pB aB nB
  destroyWindow window
