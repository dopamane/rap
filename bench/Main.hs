{-# LANGUAGE OverloadedStrings #-}
module Main where

import Data.Binary.Put
import qualified Data.ByteString.Lazy as BS
import Data.Rap
import Data.Word

main :: IO ()
main = do
  bs <- either fail (return . runPut) $ putRap riff
  BS.writeFile "bench.riff" bs

riff :: Rap
riff = Stanza "RIFF" "raff"
  [ Stanza "LIST" "INFO"
    [Verse "fooo" "baar", Verse "baaz" "zooo"]
  , Verse "data" $ BS.replicate (fromIntegral dataLen) 0xFF]
  where
    dataLen = (maxBound :: Word32) - 4095
