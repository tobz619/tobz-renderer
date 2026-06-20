{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DataKinds #-}

module Renderer.Deferred where

----------------------------------- Haskell
import Data.Vector.Storable (Vector)
import GHC.Word (Word32)
import GHC.Generics (Generic)

----------------------------------- Local
import Materials.Properties.Types
import Materials.Properties.Common
import Materials.Properties.Generic.Types
-----------------------------------


type PixelBuffer = Vector Word32

data RenderTargetOne = RenderTargetOne {
  r :: Field 'R 32,
  g :: Field 'G 32,
  b :: Field 'B 32
  } deriving (Generic, Show)
    deriving HasBitStructureRep via GenericBitStructure RenderTargetOne

data RenderTargetTwo = RenderTargetTwo {
  r :: Field 'R 32,
  g :: Field 'G 16,
  a :: Field 'A 16
  } deriving (Generic, Show)
    deriving HasBitStructureRep via GenericBitStructure RenderTargetTwo

data GBuffer = GBuffer
  { pixAlbedo :: Albedo,
    pixNormal :: Normal,
    pixSpecular :: Specular,
    pixRoughMetal :: RoughMetal,
    pixMotionVector :: MotionVector,
    pixAdditional :: U 16
  }


mkRenderTargetOne :: Packed' Albedo -> Packed' Normal -> Packed' Specular -> RenderTargetOne
mkRenderTargetOne pAlb pNorm pEmm = RenderTargetOne {
    r = Field (getPacked pAlb),
    g = Field (getPacked pNorm),
    b = Field (getPacked pEmm)
  }

mkRenderTargetTwo :: Packed' MotionVector -> Packed' RoughMetal -> U 16 -> RenderTargetTwo
mkRenderTargetTwo pMv pRough additional = RenderTargetTwo {
    r = Field (getPacked (pMv :: Packed' MotionVector)),
    g = Field (getPacked (pRough :: Packed' RoughMetal)),
    a = Field additional
}

data DeferredRenderTarget = DeferredRenderTarget
  { dRenderTargetA :: Vector (Packed' RenderTargetOne),
    dRenderTargetB :: Vector (Packed' RenderTargetTwo)
  }

rawGBufferToTargetOne :: GBuffer -> RenderTargetOne
rawGBufferToTargetOne (GBuffer !a !n !e _ _ _) =
  mkRenderTargetOne (pack' a) (pack' n) (pack' e)

rawGBufferToTargetTwo :: GBuffer -> RenderTargetTwo
rawGBufferToTargetTwo (GBuffer _ _ _ !rm !mv !ad) =
  mkRenderTargetTwo (pack' mv) (pack' rm) ad