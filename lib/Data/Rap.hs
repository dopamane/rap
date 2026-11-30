module Data.Rap (Rap(..), getRap, putRap) where

import Control.Monad
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import qualified Data.ByteString.Lazy.Char8 as BSC
import Data.Function
import Data.Functor
import Data.Word

-- | riff expression language
data Rap = Verse String ByteString | Stanza String Word32 String [Rap]
  deriving (Eq, Read, Show)

-- | rap decoder
getRap :: Get Rap
getRap = uncurry getElem =<< getHeader

getElems :: Word32 -> Get [Rap]
getElems ssz = go 0
  where
    go cnt
      | cnt == ssz = return []
      | cnt >  ssz = fail "getElems: overflow"
      | otherwise  = do
        (cid, csz) <- getHeader
        (:) <$> getElem cid csz <*> go (applyWhen (odd csz) (+ 1) $ cnt + 8 + csz)

getElem :: String -> Word32 -> Get Rap
getElem cid csz
  | cid == "RIFF" || cid == "LIST" =
    Stanza cid csz <$> fmap BSC.unpack (getLazyByteString 4) <*> getElems (csz - 4)
  | otherwise = Verse cid <$> getLazyByteString (fromIntegral csz) <* getPad csz

getHeader :: Get (String, Word32)
getHeader = (,) <$> fmap BSC.unpack (getLazyByteString 4) <*> getWord32le

getPad :: Word32 -> Get ()
getPad csz = when (odd csz) (void getWord8)

-- | rap encoder. verse length is checked, stanza size is NOT checked.
-- 4 byte ID and type lengths are checked.
putRap :: Rap -> Either String Put
putRap r = case r of
  Verse cid bs -> do
    let (bs', rest) = BS.splitAt (fromIntegral (maxBound :: Word32)) bs
    unless (BS.null rest) $ Left $ cid ++ ": length > " ++ show (maxBound :: Word32)
    check4Byte "ID" cid $> do
      putLazyByteString $ BSC.pack cid
      let csz = fromIntegral $ BS.length $ BS.copy bs'
      putWord32le csz
      putLazyByteString bs'
      when (odd csz) $ putWord8 0x00
  Stanza cid csz cty rs -> do
    check4Byte "ID" cid >> check4Byte "type" cty
    let p = mconcat
          [ putLazyByteString $ BSC.pack cid, putWord32le csz
          , putLazyByteString $ BSC.pack cty]
    mconcat . (p:) <$> mapM putRap rs

check4Byte :: String -> String -> Either String ()
check4Byte _ [_,_,_,_] = Right ()
check4Byte lbl s = Left $ "expecting 4 byte " ++ lbl ++ ": " ++ show (x ++ sufx)
  where
    (x, y) = splitAt 4 s
    sufx   = if not (null y) then "..." else ""
