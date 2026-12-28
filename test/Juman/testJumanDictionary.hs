{-# LANGUAGE OverloadedStrings #-}
-- | AI-policy: AI-generated
-- | Tests of Parser.Language.Japanese.Juman.Dictionary:
-- | 'lookupJumanDic' returns the same entries, in the same order, as testing every line
-- | of the dictionary against the sentence, and Juman.dic in the repository is sorted
-- | as 'lookupJumanDic' requires.
-- | Run from the root of the repository (as stack test does).
module Main (main) where

import qualified Data.ByteString as B        --bytestring
import qualified Data.Text.Lazy as T         --text
import qualified Data.Text.Lazy.Encoding as E --text
import Control.Monad (unless)                --base
import System.Exit (exitFailure)             --base
import qualified Parser.Language.Japanese.Juman.Dictionary as JD --lightblue

-- | The entries whose headword occurs in the sentence, found by testing every line.
linearLookup :: B.ByteString -> Int -> T.Text -> [[T.Text]]
linearLookup bytes longest sentence =
  filter (\l -> let headword = head l in
                not (T.null headword)
                && T.compareLength headword (fromIntegral longest) /= GT
                && headword `T.isInfixOf` sentence)
    $ map (T.split (== '\t')) $ T.lines $ E.decodeUtf8 $ B.fromStrict bytes

-- | Whether the two ways of searching agree on a sentence.
agree :: B.ByteString -> Int -> T.Text -> Bool
agree bytes longest sentence =
  JD.lookupJumanDic (JD.fromByteString bytes) longest sentence == linearLookup bytes longest sentence

-- | A small dictionary, sorted by the headword as UTF-8 bytes:
-- | several entries of a headword, a headword that is a prefix of another one,
-- | headwords at the first and at the last line.
small :: [T.Text]
small =
  [ "あ\t1\tx", "あい\t2\tx", "あい\t3\ty", "あいう\t4\tx", "い\t5\tx", "いう\t6\tx"
  , "う\t7\tx", "う\t8\ty", "え\t9\tx", "愛\t10\tx", "愛想\t11\tx", "近寄る\t12\tx", "ｂ\t13\tx" ]

toBytes :: [T.Text] -> Bool -> B.ByteString
toBytes ls finalNewline =
  B.toStrict $ E.encodeUtf8 $ if finalNewline then T.unlines ls else T.intercalate "\n" ls

smallSentences :: [T.Text]
smallSentences =
  [ "", "あ", "あい", "あいう", "あいうえ", "うあいう", "愛想がない", "ｂが近寄る", "お", "いいい", "ん愛" ]

realSentences :: [T.Text]
realSentences =
  [ "あの人は愛想がなくてなかなか近寄らない。"
  , "スミスはジョーンズより先に契約書を修正した。"
  , "ITELは1993年にAPCOMから契約を勝ち取りつつあった。" ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn $ label ++ ": " ++ (if ok then "ok" else "FAILED")
  return ok

main :: IO ()
main = do
  r1 <- check "small dictionary is sorted" $ JD.isSortedJumanDic $ JD.fromByteString $ toBytes small True
  r2 <- check "unsorted dictionary is detected" $ not $ JD.isSortedJumanDic $ JD.fromByteString $ toBytes (reverse small) True
  r3 <- mapM (\(nl,longest,s) -> check ("small dictionary, final newline " ++ show nl ++ ", longest " ++ show longest ++ ", " ++ show (T.length s) ++ " characters")
                                       (agree (toBytes small nl) longest s))
             [ (nl,longest,s) | nl <- [True,False], longest <- [1,2,23], s <- smallSentences ]
  r4 <- check "empty dictionary" $ null $ JD.lookupJumanDic (JD.fromByteString B.empty) 23 "あいう"
  real <- B.readFile "src/Parser/Language/Japanese/Juman/Juman.dic"
  r5 <- check "Juman.dic is sorted by the headword" $ JD.isSortedJumanDic $ JD.fromByteString real
  r6 <- check "Juman.dic has no empty headword" $ not $ any (B.isPrefixOf "\t") $ B.split 10 real
  r7 <- mapM (\(i,s) -> check ("Juman.dic, sentence " ++ show (i::Int)) (agree real 23 s)) $ zip [1..] realSentences
  unless (and $ [r1,r2,r4,r5,r6] ++ r3 ++ r7) exitFailure
