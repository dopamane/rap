-- | Resource interchange file format
module Data.Rap (Rap(..), getRap, putRap) where

import Control.Monad
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS
import qualified Data.ByteString.Lazy.Char8 as BSC
import Data.Functor
import Data.Word

-- | riff expression language
data Rap = Verse String ByteString | Stanza String String [Rap]
  deriving (Eq, Read, Show)

-- | rap decoder. checks stanza overflow.
getRap :: Get Rap
getRap = uncurry getElem =<< getHeader

getElems :: String -> String -> Word32 -> Get [Rap]
getElems cid cty ssz = go 0
  where
    go cnt
      | cnt == ssz = return []
      | cnt >  ssz = fail $ cid ++ ": " ++ cty ++ ": overflow"
      | otherwise  = do
        (cid', csz) <- getHeader
        (:) <$> getElem cid' csz <*> go (cnt + 8 + csz + if odd csz then 1 else 0)

getElem :: String -> Word32 -> Get Rap
getElem cid csz
  | cid == "RIFF" || cid == "LIST" = do
    cty <- BSC.unpack <$> getLazyByteString 4
    Stanza cid cty <$> getElems cid cty (csz - 4)
  | otherwise = Verse cid <$> getLazyByteString (fromIntegral csz) <*
    when (odd csz) (void getWord8)

getHeader :: Get (String, Word32)
getHeader = (,) <$> fmap BSC.unpack (getLazyByteString 4) <*> getWord32le

-- | rap encoder. verse length is checked, stanza size is calculated and checked.
-- 4 byte ID and type lengths are checked.
putRap :: Rap -> Either String Put
putRap r = case r of
  Verse cid bs -> do
    let (bs', rest) = BS.splitAt (fromIntegral (maxBound :: Word32)) bs
    unless (BS.null rest) $ Left $ cid ++ ": length > Word32"
    check4Byte "ID" cid $> do
      putLazyByteString $ BSC.pack cid
      let csz = fromIntegral $ BS.length bs'
      putWord32le csz
      putLazyByteString bs'
      when (odd csz) $ putWord8 0x00
  Stanza cid cty rs -> do
    check4Byte "ID" cid >> check4Byte "type" cty
    ps <- mconcat <$> mapM putRap rs
    let csz = (4 :: Integer) + fromIntegral (BS.length $ runPut ps)
    when (csz > fromIntegral (maxBound :: Word32)) $
      Left $ cid ++ ": " ++ cty ++ ": length > Word32"
    return $ mconcat
      [ putLazyByteString $ BSC.pack cid, putWord32le $ fromIntegral csz
      , putLazyByteString $ BSC.pack cty, ps]

check4Byte :: String -> String -> Either String ()
check4Byte _ [_,_,_,_] = Right ()
check4Byte lbl s = Left $ "expecting 4 byte " ++ lbl ++ ": " ++ show (x ++ sufx)
  where
    (x, y) = splitAt 4 s
    sufx   = if not (null y) then "..." else ""
