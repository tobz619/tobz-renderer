{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TypeFamilies #-}
module Entity.Mesh.Format.TGA.TGA where

import Data.ByteString (ByteString)
import Data.Int
import Data.Vector.Storable (Storable)
import Data.Word
import Materials.Properties.Generic.Types
import GHC.Generics
import Materials.Properties.Types (Packed)
import Data.Vector.Strict(Vector)
import Entity.Mesh.Common
import Data.Kind (Type)
import System.IO
import qualified Data.ByteString as BS
import Text.Megaparsec

data TGAFile = TGAFile
  { tgaFileHeader :: TGAFileHeader,
    tgaColourData :: Vector TGABitFormat,
    tgaImageData :: Vector TGABitFormat,
    tgaFileFooter :: () -- TODO
  }
  deriving (Show)

data TGAImageType
  = TGANoColourData
  | TGAColourMappedImage !Bool
  | TGAUnmappedRGB !Bool
  | TGAGreyScale !Bool
  | TGAHuffManRLEColourMapped
  | TGAHuffManRLEFourPassQuadTree
  deriving (Show)

data TGAColourMapSpec = TGAColourMapSpec
  { tgaColourMapOrigin :: Word16,
    tgaColourMapLength :: Word16,
    tgaColourMapDepth :: Word8
  }
  deriving (Show)

data TGAImageDescriptorInterleaving
  = TGANonInterleaving
  | TGAEvenOddInterleaving
  | TGAFourWayInterleaving
  | TGAEightWayInterleaving
  deriving (Show)

data TGAImageDescriptor = TGAImageDescriptor
  { tgaImageDescriptorNumAttribs :: Word8,
    tgaImageDescriptorOriginBit :: Bool,
    tgaImageDescriptorInterleaveFlag :: TGAImageDescriptorInterleaving
  }
  deriving (Show)

data TGAImageSpec = TGAImageSpec
  { tgaImageXOrigin :: Word16,
    tgaImageYOrigin :: Word16,
    tgaImageWidth :: Word16,
    tgaImageHeight :: Word16,
    tgaImageBitsPerPixel :: Word8,
    tgaColourImageDescriptor :: TGAImageDescriptor
  }
  deriving (Show)

data TGAFileHeader = TGAFileHeader
  { tgaIdFieldLength :: Word8,
    tgaColourMapType :: Bool,
    tgaImageType :: TGAImageType,
    tgaColourMapSpec :: TGAColourMapSpec,
    tgaImageSpec :: TGAImageSpec
  }
  deriving (Show)

data TGABitFormat = TGA16 !RGBA5551 | TGA24 !BGR888 | TGA32 !BGRA8888
  deriving Show