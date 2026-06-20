{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}



module Materials.Properties.Common where

import GHC.Generics (Generic)
import Materials.Properties.Generic.Types
import Materials.Properties.Types

data Normal = Normal
  { r :: Field 'R 11,
    g :: Field 'G 10,
    b :: Field 'B 11
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure Normal

data Albedo = Albedo
  { r :: Field 'R 8,
    g :: Field 'G 8,
    b :: Field 'B 8,
    a :: Field 'A 8
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure Albedo

data MotionVector = MotionVector
  { r :: Field 'R 16,
    g :: Field 'G 16
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure MotionVector

data RoughMetal = RoughMetal
  { r :: Field 'R 15,
    g :: Field 'G 1
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure RoughMetal

data Specular = Specular
  { r :: Field 'R 9,
    g :: Field 'G 9,
    b :: Field 'B 9,
    e :: Field 'E 5
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure Specular

data TGAColour = TGAColour
  {
    b :: Field B 8,
    g :: Field G 8,
    r :: Field R 8,
    a :: Field A 8
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure TGAColour
