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

data Rap = Verse String ByteString | Stanza String String [Rap]
  deriving (Eq, Read, Show)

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
    Stanza cid <$> fmap BSC.unpack (getLazyByteString 4) <*> getElems (csz - 4)
  | otherwise = Verse cid <$> getLazyByteString (fromIntegral csz) <* getPad csz

getHeader :: Get (String, Word32)
getHeader = (,) <$> fmap BSC.unpack (getLazyByteString 4) <*> getWord32le

getPad :: Word32 -> Get ()
getPad csz = when (odd csz) (void getWord8)

putRap :: Rap -> Either String Put
putRap r = case r of
  Verse cid bs -> do
    let (bs', rest) = BS.splitAt (fromIntegral (maxBound :: Word32)) bs
    unless (BS.null rest) $ Left $ cid ++ " byte length > " ++ show (maxBound :: Word32)
    check4Byte "ID" cid $> do
      putLazyByteString $ BSC.pack cid
      let csz = fromIntegral $ BS.length bs'
      putWord32le csz
      putLazyByteString bs'
      when (odd csz) $ putWord8 0x00
  Stanza cid cty rs -> do
    check4Byte "ID" cid >> check4Byte "type" cty
    p <- putRaps cid cty rs
    let n = 4 + (fromIntegral . BS.length) (runPut p)
    checkLen cid cty n $> do
      putLazyByteString $ BSC.pack cid
      putWord32le $ fromIntegral n
      putLazyByteString (BSC.pack cty) <> p

putRaps :: String -> String -> [Rap] -> Either String Put
putRaps cid cty = go 0
  where
    go _ [] = Right mempty
    go n (r:rs) = do
      p <- putRap r
      let n' = n + (fromIntegral . BS.length) (runPut p)
      checkLen cid cty n'
      (p <>) <$> go n' rs

check4Byte :: String -> String -> Either String ()
check4Byte _ [_,_,_,_] = Right ()
check4Byte lbl s = Left $ "expecting 4 byte " ++ lbl ++ ": " ++ show (x ++ sufx)
  where
    (x, y) = splitAt 4 s
    sufx   = if not (null y) then "..." else ""

checkLen :: String -> String -> Integer -> Either String ()
checkLen cid cty n
  | n > fromIntegral (maxBound :: Word32) =
    Left $ cid ++ ": " ++ cty ++ ": length > " ++ show (maxBound :: Word32)
  | otherwise = Right ()
