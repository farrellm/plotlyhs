{-# LANGUAGE OverloadedStrings #-}

-- | PNG images as data URIs, for "Graphics.Plotly.Express"'s @imshow@.
module Graphics.Plotly.Internal.Png
  ( PngColor (..),
    pngDataUri,
  )
where

import Codec.Compression.Zlib (CompressParams (..), compressWith, compressionLevel, defaultCompressParams)
import Data.Bits (complement, shiftR, xor, (.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector.Unboxed qualified as U
import Data.Word (Word32, Word8)

-- | The channels of a pixel.
data PngColor
  = -- | One: grey.
    PngGrey
  | -- | Red, green and blue.
    PngRgb
  | -- | Red, green, blue and opacity.
    PngRgba
  deriving stock (Eq, Show)

-- | A PNG of rows of pixels, each a byte per channel, as a base64 data URI,
-- compressed at a zlib level from 0 to 9.
pngDataUri :: Int -> PngColor -> [[[Word8]]] -> Text
pngDataUri level color rows =
  "data:image/png;base64," <> TE.decodeLatin1 (Base64.encode (BL.toStrict png))
  where
    height = length rows
    width = case rows of
      r : _ -> length r
      [] -> 0
    colorType :: Word8
    colorType = case color of
      PngGrey -> 0
      PngRgb -> 2
      PngRgba -> 6
    -- Each row starts with filter type 0, none.
    raw = B.toLazyByteString (foldMap (\r -> B.word8 0 <> foldMap (foldMap B.word8) r) rows)
    params = defaultCompressParams {compressLevel = compressionLevel (max 0 (min 9 level))}
    png =
      B.toLazyByteString $
        B.byteString (BS.pack [137, 80, 78, 71, 13, 10, 26, 10])
          <> chunk "IHDR" (B.toLazyByteString (B.word32BE (fromIntegral width) <> B.word32BE (fromIntegral height) <> B.word8 8 <> B.word8 colorType <> B.word8 0 <> B.word8 0 <> B.word8 0))
          <> chunk "IDAT" (compressWith params raw)
          <> chunk "IEND" BL.empty
    chunk :: BL.ByteString -> BL.ByteString -> B.Builder
    chunk name body =
      let typed = name <> body
       in B.word32BE (fromIntegral (BL.length body)) <> B.lazyByteString typed <> B.word32BE (crc32 typed)

-- | The CRC-32 of PNG chunks.
crc32 :: BL.ByteString -> Word32
crc32 = complement . BL.foldl' step 0xffffffff
  where
    step c b = (table U.! fromIntegral ((c `xor` fromIntegral b) .&. 0xff)) `xor` (c `shiftR` 8)
    table :: U.Vector Word32
    table = U.generate 256 (\n -> iterate bit (fromIntegral n) !! 8)
    bit c = if c .&. 1 == 1 then 0xedb88320 `xor` (c `shiftR` 1) else c `shiftR` 1
