{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Materials.Properties.Types where

import Control.Parallel.Strategies (NFData)
import Data.Bits (Bits (complement), FiniteBits, shiftL, shiftR, (.&.), (.|.))
import Data.Kind (Type)
import Data.Type.Bool (If)
import Data.Typeable
import Foreign (Storable)
import GHC.TypeLits (KnownNat, natVal)
import GHC.TypeNats (Nat)
import GHC.TypeNats qualified as Nat
import GHC.Word (Word16, Word32, Word64, Word8)
import System.Random (Random, RandomGen)

newtype Field (name :: Channel) (width :: Nat) = Field (U width)
newtype U (n :: Nat) = MkU {unU :: FromSizeToType n}

type family FromSizeToType (n :: Nat) :: Type where
  FromSizeToType w =
    If
      (w Nat.<=? 8)
      Word8
      ( If
          (w Nat.<=? 16)
          Word16
          ( If
              (w Nat.<=? 32)
              Word32
              (If (w Nat.<=? 64) Word64 Word)
          )
      )

deriving newtype instance (Show (U w)) => Show (Field name w)

deriving newtype instance (Eq (U w)) => Eq (Field name w)

deriving newtype instance (Num (U w)) => Num (Field name w)

deriving newtype instance (Integral (U w)) => Integral (Field name w)

deriving newtype instance (Enum (U w)) => Enum (Field name w)

deriving newtype instance (Bits (U w)) => Bits (Field name w)

deriving newtype instance (Real (U w)) => Real (Field name w)

deriving newtype instance (Ord (U w)) => Ord (Field name w)

deriving newtype instance (Bounded (U w)) => Bounded (Field name w)

deriving newtype instance (Random (U w)) => Random (Field name w)

deriving newtype instance (RandomGen (U w)) => RandomGen (Field name w)

deriving newtype instance (NFData (U w)) => NFData (Field name w)

deriving newtype instance (Storable (U w)) => Storable (Field name w)

data BitStructure (fs :: [Type]) where
  End :: BitStructure '[]
  (:&:) :: !(Field name w) -> !(BitStructure fs) -> BitStructure (Field name w ': fs)

infixr 5 :&:

deriving instance Show (BitStructure '[])

deriving instance (Show (Field name w), Show (BitStructure fs)) => Show (BitStructure (Field name w : fs))

deriving newtype instance (Show (FromSizeToType n)) => Show (U n)

deriving newtype instance (Eq (FromSizeToType n)) => Eq (U n)

deriving newtype instance (Ord (FromSizeToType n)) => Ord (U n)

deriving newtype instance (Num (FromSizeToType n)) => Num (U n)

deriving newtype instance (Storable (FromSizeToType n)) => Storable (U n)

deriving newtype instance (Enum (FromSizeToType n)) => Enum (U n)

-- deriving newtype instance (Bounded (FromSizeToType n)) => Bounded (U n)

deriving newtype instance (Bits (FromSizeToType n)) => Bits (U n)

deriving newtype instance (FiniteBits (FromSizeToType n)) => FiniteBits (U n)

deriving newtype instance (Real (FromSizeToType n)) => Real (U n)

deriving newtype instance (Integral (FromSizeToType n)) => Integral (U n)

deriving newtype instance (Random (FromSizeToType n)) => Random (U n)

deriving newtype instance (RandomGen (FromSizeToType n)) => RandomGen (U n)

deriving newtype instance (NFData (FromSizeToType n)) => NFData (U n)

instance (KnownU n) => Bounded (U n) where
  minBound = 0
  maxBound
    | natVal (Proxy @n) <= 8 = (fromIntegral (maxBound :: Word8)) `shiftR` (8 - fromInteger (natVal (Proxy @n)))
    | natVal (Proxy @n) <= 16 = (fromIntegral (maxBound :: Word16)) `shiftR` (16 - fromInteger (natVal (Proxy @n)))
    | natVal (Proxy @n) <= 32 = ((fromIntegral (maxBound :: Word32))) `shiftR` (32 - fromInteger (natVal (Proxy @n)))
    | otherwise = (fromIntegral (maxBound :: Word64)) `shiftR` (64 - max 64 (fromInteger (natVal (Proxy @n))))

type KnownU (w :: Nat) = (KnownNat w, Bits (U w), Real (U w), Integral (U w))

type family PackedWidth (fs :: [Type]) :: Nat where
  PackedWidth '[] = 0
  PackedWidth (Field name n ': ns) = n Nat.+ (PackedWidth ns)

deriving newtype instance (Eq (U (PackedWidth fs))) => Eq (Packed fs)

deriving newtype instance (Ord (U (PackedWidth fs))) => Ord (Packed fs)

deriving newtype instance (Num (U (PackedWidth fs))) => Num (Packed fs)

deriving newtype instance (Show (U (PackedWidth fs))) => Show (Packed fs)

deriving newtype instance (Enum (U (PackedWidth fs))) => Enum (Packed fs)

deriving newtype instance (Bounded (U (PackedWidth fs))) => Bounded (Packed fs)

deriving newtype instance (Bits (U (PackedWidth fs))) => Bits (Packed fs)

deriving newtype instance (FiniteBits (U (PackedWidth fs))) => FiniteBits (Packed fs)

deriving newtype instance (Real (U (PackedWidth fs))) => Real (Packed fs)

deriving newtype instance (Integral (U (PackedWidth fs))) => Integral (Packed fs)

deriving newtype instance (Storable (U (PackedWidth fs))) => Storable (Packed fs)

deriving newtype instance (NFData (U (PackedWidth fs))) => NFData (Packed fs)

class (KnownU (PackedWidth fs)) => Packable (fs :: [Type]) where
  pack :: BitStructure fs -> Packed fs
  unpack :: Packed fs -> BitStructure fs

instance Packable '[] where
  pack End = 0
  unpack _ = End

instance
  ( Packable ws,
    KnownU width,
    KnownU (width Nat.+ PackedWidth ws)
  ) =>
  Packable (Field name width ': ws)
  where
  pack (Field !val :&: !rest) =
    let !offset = fromIntegral $! natVal (Proxy @(PackedWidth ws))
        !bits = fromIntegral val `shiftL` offset
     in bits .|. fromIntegral (pack @ws rest)

  unpack !val =
    let !width = fromIntegral $ natVal (Proxy @width)
        !offset = fromIntegral $ natVal (Proxy @(PackedWidth ws))
        !extracted = (val `shiftR` offset) .&. ((1 `shiftL` width) - 1) -- Be careful not to truncate val too early
     in Field @name @width (fromIntegral extracted) :&: unpack @ws (fromIntegral val)

type family FieldOffset (name :: Channel) (fs :: [Type]) :: Nat where
  FieldOffset n (Field n _ : fs) = PackedWidth fs
  FieldOffset n (Field o _ : fs) = FieldOffset n fs
  FieldOffset _ '[] = 0

type family FieldWidth (name :: Channel) (fs :: [Type]) :: Nat where
  FieldWidth n (Field n w : _) = w
  FieldWidth n (Field o _ : fs) = FieldWidth n fs
  FieldWidth _ '[] = 0

fieldWidth :: forall name fs. (KnownU (FieldWidth name fs)) => Int
fieldWidth = fromIntegral $! natVal (Proxy @(FieldWidth name fs))

fieldOffset :: forall name fs. (KnownU (FieldOffset name fs)) => Int
fieldOffset = fromIntegral $! natVal (Proxy @(FieldOffset name fs))

class
  (KnownU (FieldOffset name fs), KnownU (FieldWidth name fs), Packable fs) =>
  Pluckable (name :: Channel) (fs :: [Type])
  where
  pluck :: Packed fs -> U (FieldWidth name fs)

instance
  (KnownU (FieldOffset name fs), KnownU (FieldWidth name fs), Packable fs) =>
  Pluckable name fs
  where
  pluck (Packed val) =
    let offset = fieldOffset @name @fs
        width = fieldWidth @name @fs
        mask = ((1 `shiftL` width) - 1)
        bits = val `shiftR` offset
     in fromIntegral $ (bits .&. mask)
  {-# INLINABLE pluck #-}

class Pokeable (name :: Channel) (fs :: [Type]) where
  poke :: U (FieldWidth name fs) -> Packed fs -> Packed fs
  update :: (Int -> Int) -> Packed fs -> Packed fs

instance (Packable fs, KnownU (FieldOffset name fs), (KnownU (FieldWidth name fs))) => Pokeable name fs where
  poke newVal (Packed val) =
    let offset = fieldOffset @name @fs
        width = fieldWidth @name @fs
        mask = ((1 `shiftL` width) - 1) `shiftL` offset
        newBits = fromIntegral newVal `shiftL` offset
     in Packed $! (val .&. complement mask) .|. newBits
  {-# INLINE poke #-}
  
  
  update f old = let
    !oldV = pluck @name old
    !newV = fromIntegral $ (max 0 . min (fromIntegral (maxBound :: U (FieldWidth name fs))) $! f (fromIntegral oldV))
    in poke @name newV old
  {-# INLINE update #-}


class PackToTarget (target :: [Type]) r where
  packStep :: (BitStructure target -> r) -> WithFields target r

type family WithFields (fs :: [Type]) r where
  WithFields '[] r = r
  WithFields (Field name w ': ws) r = Field name w -> WithFields ws r

instance PackToTarget '[] r where
  packStep fillFunc = fillFunc End

instance (KnownU w, PackToTarget ws r) => PackToTarget (Field name w ': ws) r where
  packStep ::
    (KnownU w, PackToTarget ws r) =>
    (BitStructure (Field name w : ws) -> r) ->
    WithFields (Field name w : ws) r
  packStep fillFunc field = packStep @ws @r (\rest -> fillFunc (field :&: rest))


packAs ::
  forall struct.
  (Packable struct, PackToTarget struct (Packed struct)) =>
  WithFields struct (Packed struct)
packAs = packStep @struct @(Packed struct) pack

newtype Packed (fs :: [Type]) = Packed {getPacked :: U (PackedWidth fs)}

data ExtraType = Alpha | Emissivity

data Channel = R | G | B | A | E | I

-- floatToField :: forall n w. (KnownU w) => Float -> Field n w
-- floatToField !val = round $! val * (fromIntegral @(Field n w) maxBound)