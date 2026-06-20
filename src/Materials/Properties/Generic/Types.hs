{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Materials.Properties.Generic.Types where

import Data.Kind (Type)
import GHC.Generics
import GHC.TypeLits
import Materials.Properties.Types
import Unsafe.Coerce (unsafeCoerce)
import Numeric

type family Append (xs :: [k]) (ys :: [k]) :: [k] where
  Append '[] ys = ys
  Append (x ': xs) ys = x ': Append xs ys

type family Packed' (a :: Type) :: Type where
  Packed' a = Packed (GLayout (Rep a))

-- | Unfortunately takes converts to and from generic representation of BitStructure 
--   rather than handwritten BitStructure
class HasBitStructureRep a where
  -- toStruct :: a -> BitStructure (GLayout (Rep a))
  -- fromStruct :: BitStructure (GLayout (Rep a)) -> a
  pack' :: a -> Packed' a
  unpack' :: Packed' a -> a

-- | Class for making BitStructures generically
class GToBitStructure f where
  type GLayout f :: [Type]
  gToStruct :: f a -> BitStructure (GLayout f)


instance GToBitStructure U1 where
  type GLayout U1 = '[]
  {-# INLINE gToStruct #-}
  gToStruct U1 = End

-- | Combines intermediate generic structures together.
instance (GToBitStructure a, GToBitStructure b) => GToBitStructure (a :*: b) where
  type GLayout (a :*: b) = GLayout a `Append` GLayout b
  {-# INLINE gToStruct #-}
  gToStruct (a :*: b) = gToStruct a `appendStructure` gToStruct b
    where
      appendStructure :: BitStructure as -> BitStructure bs -> BitStructure (as `Append` bs)
      appendStructure End ys = ys
      appendStructure (x :&: xs) ys = x :&: appendStructure xs ys


instance (GToBitStructure f) => GToBitStructure (D1 m f) where
  type GLayout (D1 m f) = GLayout f
  {-# INLINE gToStruct #-}
  gToStruct (M1 x) = gToStruct x

instance (GToBitStructure f) => GToBitStructure (C1 m f) where
  type GLayout (C1 m f) = GLayout f
  {-# INLINE gToStruct #-}
  gToStruct (M1 x) = gToStruct x

-- | If we have a record selector that points to a Field name w, add it to our list
instance (KnownNat w) => GToBitStructure (S1 m (Rec0 (Field name w))) where
  type GLayout (S1 m (Rec0 (Field name w))) = '[Field name w]
  {-# INLINE gToStruct #-}
  gToStruct (M1 (K1 !f)) = f :&: End

-- | Generates type level lists from the generic types of interest.
type family ToList (f :: k -> Type) :: [Type] where
  ToList (M1 i c f) = ToList f
  ToList (f :*: g) = ToList f `Append` ToList g
  ToList (K1 i v) = '[v]

-- | When going from a BitStructure, find the first element and convert it into a Rep
--   and also return the remaining structure to recursively walk through
class GFromBitStructure f where
  gFromStruct :: BitStructure (ToList f `Append` rest) -> (f p, BitStructure rest)

instance (GFromBitStructure f) => GFromBitStructure (D1 m f) where
  {-# INLINE gFromStruct #-}
  gFromStruct fs =
    let ~(!x, !rest) = gFromStruct fs
     in (M1 x, rest)

instance (GFromBitStructure f) => GFromBitStructure (C1 m f) where
  {-# INLINE gFromStruct #-}
  gFromStruct fs =
    let ~(!x, !rest) = gFromStruct fs
     in (M1 x, rest)

-- | Since we're only dealing with the first element, we can be assured that the w 
--   here is the same as what we later assign
instance (KnownU w) => GFromBitStructure (S1 m (Rec0 (Field name w))) where
  {-# INLINE gFromStruct #-}
  gFromStruct (!(Field w) :&: !rest) = (M1 (K1 (Field @name @w w)), rest)

-- | Couldn't acheive this any other way; after learning about unsafeCoerce it seemed the most sensible way
--   reducing the type level lists inferred by GHC would have returned the same result.
--   Will certainly not make it a habit
instance (GFromBitStructure a, GFromBitStructure b) => GFromBitStructure (a :*: b) where
  {-# INLINE gFromStruct #-}
  gFromStruct fs =
    let (!l, !mid) = gFromStruct @a (unsafeCoerce fs)
        (!r, !end) = gFromStruct @b mid
     in (l :*: r, end)

-- | Newtype that is later used for DerivingVia
newtype GenericBitStructure a = GenericBitStructure a

deriving newtype instance (Generic a) => Generic (GenericBitStructure a)

instance (Generic a, Packable (GLayout (Rep a)) ,GFromBitStructure (Rep a), GToBitStructure (Rep a)) => HasBitStructureRep (GenericBitStructure a) where
  -- toStruct = defaultToStruct
  -- fromStruct = defaultFromStruct
  {-# INLINE pack' #-}
  pack' :: (Generic a, Packable (GLayout (Rep a)), GFromBitStructure (Rep a), GToBitStructure (Rep a)) =>
           GenericBitStructure a -> Packed' (GenericBitStructure a)
  pack' = pack . defaultToStruct
  {-# INLINE unpack' #-}
  unpack' :: (Generic a, Packable (GLayout (Rep a)), GFromBitStructure (Rep a), GToBitStructure (Rep a)) =>
             Packed' (GenericBitStructure a) -> GenericBitStructure a
  unpack' = defaultFromStruct . unpack

defaultToStruct :: (GToBitStructure (Rep a), Generic a) => a -> BitStructure (GLayout (Rep a))
defaultToStruct = gToStruct . from
{-# INLINE defaultToStruct #-}


-- | The type applications here represent the two type-level arguments that get passed to `Append`.
--   Since we append the BitStructure (Rep a) layout appended to empty list, it is functionally the same as
--   just having the BitStructure (Rep a) list.
--   unsafeCoerce is to prove to the type checker that (ToList (Rep a) `Append` '[]) is the same as GLayout (Rep a)
defaultFromStruct :: forall a. (GFromBitStructure (Rep a), Generic a) => BitStructure (GLayout (Rep a)) -> a
defaultFromStruct structure =
  let !(!rep, _) = gFromStruct @(Rep a) @'[] (unsafeCoerce structure)
   in to $! rep
{-# INLINE defaultFromStruct #-}

data R11G11B10 = R11G11B10
  { r :: Field 'R 11,
    g :: Field 'G 11,
    b :: Field 'B 10
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure R11G11B10

data RGBA5551 = RGBA5551 {
    r :: !(Field 'R 5),
    g :: !(Field 'G 5),
    b :: !(Field 'B 5),
    a :: !(Field 'A 1)
  } deriving stock (Show, Generic)
    deriving HasBitStructureRep via GenericBitStructure RGBA5551

data RGBA8888 = RGBA8888 {
    r :: !(Field 'R 8),
    g :: !(Field 'G 8),
    b :: !(Field 'B 8),
    a :: !(Field 'A 8)
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure RGBA8888 

data BGRA8888 = BGRA8888 {
    b :: !(Field 'B 8),
    g :: !(Field 'G 8),
    r :: !(Field 'R 8),
    a :: !(Field 'A 8)
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure BGRA8888 

data BGR888 = BGR888 {
    b :: !(Field 'B 8),
    g :: !(Field 'G 8),
    r :: !(Field 'R 8)
  }
  deriving (Generic, Show)
  deriving HasBitStructureRep via GenericBitStructure BGR888


-- >>> testPixel
-- R11G11B10 {r = 255, g = 2052, b = 124}

testPixel = R11G11B10 255 2051 124

-- >>> flip showBin "" $ testConversion
-- "11111111000000000110001111100"
testConversion :: Packed [Field 'R 11, Field G 11, Field B 10]
testConversion = pack' $ testPixel

-- >>> testConversion2
-- R11G11B10 {r = 255, g = 3, b = 124}
testConversion2 :: R11G11B10
testConversion2 = unpack' . pack'  $ testPixel

-- >>> testConversion3
-- 4294967294
testConversion3 :: Packed [Field 'R 8, Field G 8, Field B 8, Field A 8]
testConversion3 = pack' $ RGBA8888 255 255 255 254
