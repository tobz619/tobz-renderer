{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

module Renderer.Common where

import Control.Parallel.Strategies
import Entity.Mesh.Common
import GHC.Generics
import Materials.Properties.Generic.Types
import Materials.Properties.Types
import qualified Data.Vector.Storable as VS 
import qualified Debug.Trace as Debug
import Data.Kind
import Foreign.Storable (Storable)
import Data.Data (Proxy)
import Data.Vector.Unboxed (Unbox)
import Control.Parallel
import Geomancy.IVec2
import Geomancy.Vec3

data CanvasColour = CanvasColour
  { r :: !(Field 'R 8),
    g :: !(Field 'G 8),
    b :: !(Field 'B 8)
  }
  deriving (Generic, Show)
  deriving (HasBitStructureRep) via GenericBitStructure CanvasColour

instance Semigroup CanvasColour where 
  (<>) = addCanvCol

instance Monoid CanvasColour where
  mempty = CanvasColour 0 0 0

addPackedCanvCol :: Packed' CanvasColour -> Packed' CanvasColour -> Packed' CanvasColour
addPackedCanvCol !p0 !p1 =
  let !pR1 = pluck @'R p1
      !pG1 = pluck @'G p1
      !pB1 = pluck @'B p1
      !res = update @'R ((+) (fromIntegral pR1))
        . update @'G ((+) (fromIntegral pG1))
        . update @'B ((+) (fromIntegral pB1))
        $ p0  
   in res
{-# INLINE addPackedCanvCol #-}


clamped :: forall name w. (KnownU w, Show (U w)) => Field name w -> Field name w -> Field name w
clamped !x !y = fromIntegral @Integer res
  where
    res = max 0 . min (fromIntegral (maxBound :: U w)) $ (fromIntegral x + fromIntegral y)

addCanvCol :: CanvasColour -> CanvasColour -> CanvasColour
addCanvCol !(CanvasColour !r !g !b) !(CanvasColour !r1 !g1 !b1) =
  CanvasColour (clamped r r1) (clamped g g1) (clamped b b1)

addVertCol :: VertexColour -> VertexColour -> VertexColour
addVertCol (VertexColour r g b a) (VertexColour r1 g1 b1 _) =
  VertexColour (clamped r r1) (clamped g g1) (clamped b b1) a

newtype Width = Width Int
  deriving newtype (Show, Eq, Ord, Enum, Num, Real, Integral)

newtype Height = Height Int
  deriving newtype (Show, Eq, Ord, Enum, Num, Real, Integral)

data Dimensions = Dimensions {dWidth :: Width, dHeight :: Height}
  deriving (Show, Eq, Ord)

newtype WorldSpace = WorldSpace {getWorldSpaceVertex :: Vertex}
  deriving (Show)

newtype ViewSpace = ViewSpace {getViewSpaceVertex :: Vertex}
  deriving newtype (Show, NFData)

newtype ProjectionSpace = ProjectionSpace {getProjectionSpaceVertex :: Vertex}
  deriving newtype (Show)

data CubeMap v a = CubeMap {
    cmFront :: v a,
    cmBack :: v a,
    cmLeft :: v a,
    cmRight :: v a,
    cmTop :: v a,
    cmBottom :: v a
  }

type ZCube = CubeMap VS.Vector Float

data Resolution = ResolutionFull | ResolutionQuarter | ResolutionSixteenth

mkNormalCubeMap :: Dimensions -> Resolution -> ZCube
mkNormalCubeMap dims res = mkCubeMap' VS.replicate dims res maxDist

mkColCubeMap dims res = mkCubeMap' VS.replicate dims res (pack' defAlbColour)

mkCubeMap' f (Dimensions w h) res defVal = 
  let factor = case res of
                    ResolutionFull -> 1 
                    ResolutionQuarter -> 2 
                    ResolutionSixteenth -> 4
      mp = f (fromIntegral w `div` factor  *  fromIntegral h `div` factor) defVal
      in CubeMap mp mp mp mp mp mp 



type AlbedoBuffer = VS.Vector (Packed' VertexColour)
type Canvas = VS.Vector (Packed' CanvasColour)
type NormalBuffer =  VS.Vector Normal
type PositionBuffer =  VS.Vector VertexPosition

data FragmentInfo = FragmentInfo
  { getFragmentPixel :: !(IVec2),
    getFragmentZ :: !Float,
    getFragmentNorm :: !(Maybe Normal),
    getFragmentColour :: !(Maybe VertexColour)
  }
  deriving (Show, Generic)
  deriving anyclass (NFData)

getIndex :: Integral a => a -> IVec2 -> Int
getIndex (fromIntegral -> w) (WithIVec2 (fromIntegral -> x)  (fromIntegral -> y)) = y * w + x

defAlbColour :: VertexColour
defAlbColour = VertexColour 0xb5 0x43 0xb5 0xff

defNormal :: Normal
defNormal = vec3 0 0 0

maxDist :: Float
maxDist = 1e12