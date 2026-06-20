{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE TypeFamilies #-}

module Entity.Mesh.Format.TGA.Parser where

import Control.Monad (foldM, replicateM)
import Control.Parallel
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (unfoldr)
import Data.Vector.Storable qualified as VS
import Data.Vector.Strict qualified as V
import Data.Void (Void)
import Data.Word
import Debug.Trace qualified as Debug
import Entity.Mesh.Common
import Entity.Mesh.Format.TGA.TGA
import Entity.Mesh.Mesh
import GHC.Base (Type)
import Materials.Properties.Generic.Types
import System.IO
import Text.Megaparsec
import Text.Megaparsec.Byte.Binary

class IsTextureFile a where
  type OutputFile a :: Type
  openTexture :: a -> IO (OutputFile a)

instance IsTextureFile DiffuseTGAFile where
  type OutputFile DiffuseTGAFile = DiffuseTextureData
  openTexture :: DiffuseTGAFile -> IO (OutputFile DiffuseTGAFile)
  openTexture (DiffuseTGAFile fn) =
    withBinaryFile fn ReadMode $ \h -> do
      bytes <- BS.hGetContents h
      !res <- either (error . errorBundlePretty) id <$> runParserT tgaParser "" bytes
      pure $! DiffuseTGA res

instance IsTextureFile NormalTGAFile where
  type OutputFile NormalTGAFile = NormalTextureData
  openTexture :: NormalTGAFile -> IO (OutputFile NormalTGAFile)
  openTexture (NormalTGAFile fn) =
    withBinaryFile fn ReadMode $ \h -> do
      bytes <- BS.hGetContents h
      !res <- either (error . errorBundlePretty) id <$> runParserT tgaParser "" bytes
      pure $! NormalTGA res

instance IsTextureFile SpecularTGAFile where
  type OutputFile SpecularTGAFile = SpecularTextureData
  openTexture :: SpecularTGAFile -> IO (OutputFile SpecularTGAFile)
  openTexture (SpecularTGAFile fn) =
    withBinaryFile fn ReadMode $ \h -> do
      bytes <- BS.hGetContents h
      !res <- either (error . errorBundlePretty) id <$> runParserT tgaParser "" bytes
      pure $! SpecularTGA res

type TGAParser m = ParsecT Void ByteString m

parseColourMapType :: TGAParser m Bool
parseColourMapType = do
  present <- word8
  pure (present .&. 1 == 1)

parseImageType :: TGAParser m (TGAImageType, Bool)
parseImageType = do
  encoding <- word8
  let !enumeration =
        case encoding .&. 3 of
          0 -> TGANoColourData
          1 -> TGAColourMappedImage rle
          2 -> TGAUnmappedRGB rle
          3 -> TGAGreyScale rle
          _ -> case encoding of
            32 -> TGAHuffManRLEColourMapped
            33 -> TGAHuffManRLEFourPassQuadTree
            _ -> TGANoColourData
      !rle = encoding .&. 8 == 8

  pure $! (enumeration, rle)

parseColourMapSpec :: TGAParser m TGAColourMapSpec
parseColourMapSpec =
  TGAColourMapSpec <$> word16le <*> word16le <*> (checker =<< word8)
  where
    checker val
      | val `notElem` [0, 16, 24, 32] = fail $ "Invalid ColourMap encoding size: " ++ show val
      | otherwise = pure val

parseImageSpec :: TGAParser m TGAImageSpec
parseImageSpec = do
  let handlePixelSize parsed
        | parsed `notElem` [0, 16, 24, 32] = fail $ "Invalid Image encoding size: " ++ show parsed
        | otherwise = pure parsed

      failmsg = fail $ "Unknown attribute size with associated encoding"
      validAttrib 16 s
        | s `elem` [0, 1] = pure s
        | otherwise = failmsg
      validAttrib 24 s
        | s == 0 = pure s
        | otherwise = failmsg
      validAttrib 32 s
        | s == 8 = pure s
        | otherwise = failmsg
      validAttrib bpp attr =
        fail $
          "Invalid attribute size of: "
            ++ show attr
            ++ " for "
            ++ show bpp
            ++ " bpp"
      handleDescriptorByte bpp byte =
        let pixelAttribs = validAttrib bpp $ (byte .&. 15)
            originPos = (byte .&. 32 `shiftR` 5) == 0
            interleaving = case byte `shiftR` 6 of
              0 -> pure TGANonInterleaving
              1 -> pure TGAEvenOddInterleaving
              2 -> pure TGAFourWayInterleaving
              3 -> pure TGAEightWayInterleaving
              _ -> fail "Not possible / Unknown flag"
         in TGAImageDescriptor <$> pixelAttribs <*> pure originPos <*> interleaving
  xPos <- word16le
  yPos <- word16le
  width <- word16le
  height <- word16le
  pixelSize <- handlePixelSize =<< word8
  descriptor <- handleDescriptorByte pixelSize =<< word8
  pure $! TGAImageSpec xPos yPos width height pixelSize descriptor

parseTGAHeader :: ParsecT Void ByteString m (TGAFileHeader, Bool)
parseTGAHeader = do
  headerLen <- word8
  colourMap <- parseColourMapType
  ~(imageType, rle) <- parseImageType
  mapSpec <- parseColourMapSpec
  imageSpec <- parseImageSpec
  pure $! (TGAFileHeader headerLen colourMap imageType mapSpec imageSpec, rle)

parseTGAData :: Word8 -> TGAFileHeader -> Bool -> TGAParser m (V.Vector TGABitFormat, V.Vector TGABitFormat)
parseTGAData imageIDLen header rle = do
  _ <- replicateM (fromIntegral imageIDLen) word8
  let bitsPerPixel = tgaImageBitsPerPixel . tgaImageSpec $! header
      colMapLength = fromIntegral . tgaColourMapLength . tgaColourMapSpec $! header
      numImageEntries = (*) <$> fromIntegral . tgaImageHeight <*> fromIntegral . tgaImageWidth <$> tgaImageSpec $! header
      !colMapData = Debug.trace ("NumColMapEntries: " ++ show colMapLength) $ (V.fromListN colMapLength) <$> parsePixels bitsPerPixel colMapLength False
      !tgaData = Debug.trace ("NumImageEntries: " ++ show numImageEntries) $ (V.fromListN numImageEntries) <$> parsePixels bitsPerPixel numImageEntries rle
  colMapData `par` tgaData `pseq` liftA2 (,) colMapData tgaData

-- parsePixels :: Bool -> Word8 -> TGAParser m [TGABitFormat]
parsePixels :: Word8 -> Int -> Bool -> TGAParser m [TGABitFormat]
parsePixels !bitsPerPixel !numEntries !rle
  | not rle = replicateM numEntries parsePixelBits
  | otherwise = loop numEntries
  where
    loop :: Int -> TGAParser m [TGABitFormat]
    loop !n
      | n <= 0 = pure []
      | otherwise = do
          infoByte <- word8
          let reps = (fromIntegral $ infoByte .&. 0x7f) + 1
              rleChunk = infoByte .&. 0x80 == 0x80
          !res <-
            if rleChunk
              then do
                !pixel <- parsePixelBits
                pure $ replicate reps pixel
              else replicateM reps parsePixelBits
          liftA2 (++) (pure res) (loop (n - (length res)))

    parsePixelBits :: TGAParser m TGABitFormat
    parsePixelBits =
      case bitsPerPixel of
        32 ->
          fmap
            TGA32
            ( BGRA8888
                <$> (fromIntegral <$> word8)
                <*> (fromIntegral <$> word8)
                <*> (fromIntegral <$> word8)
                <*> (fromIntegral <$> word8)
            )
        24 ->
          fmap
            TGA24
            ( BGR888
                <$> (fromIntegral <$> word8)
                <*> (fromIntegral <$> word8)
                <*> (fromIntegral <$> word8)
            )
        16 ->
          fmap
            TGA16
            ( do
                lo <- word8
                hi <- word8
                let a' = fromIntegral $ lo `shiftR` 7
                    r' = fromIntegral $ lo `shiftR` 2 .&. 0b11111
                    g' = fromIntegral $ (lo .&. 3 `shiftL` 2) .|. (hi .&. 0b11100000 `shiftR` 5)
                    b' = fromIntegral $ hi .&. 0b11111
                pure $! RGBA5551 r' g' b' a'
            )
        _ -> fail "Unrecognised bit format therefore, no data has been parsed"

tgaParser :: ParsecT Void ByteString m TGAFile
tgaParser = do
  (!header, rle) <- parseTGAHeader
  (!td, !imd) <- parseTGAData (tgaIdFieldLength header) header rle
  pure $! TGAFile header td imd ()

test :: IO ()
test = do
  bs <- BS.readFile file
  parseTest tgaParser bs
  where
    file = "diablo3_pose_diffuse.tga"