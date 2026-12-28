{-# OPTIONS -Wall #-}

{-|
Module      : Parser.Language.Japanese.Juman.Dictionary
Copyright   : (c) Daisuke Bekki, 2026
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta
AI-policy   : AI-generated

Juman.dic kept in memory as it is in the file, and the search for the entries
whose headword occurs in a sentence.

The lines of Juman.dic must be sorted by their headword (the first column),
compared as UTF-8 bytes. Then the entries of a headword are found by a binary search,
and the entries needed for a sentence are found by searching for each of its substrings,
instead of testing every line of the dictionary against the sentence.
The file is not decoded or split when it is loaded; only the lines that are found are.
-}

module Parser.Language.Japanese.Juman.Dictionary (
  JumanDic
  , loadJumanDic
  , fromByteString
  , lookupJumanDic
  , entriesOf
  , isSortedJumanDic
  ) where

import qualified Data.ByteString as B            --bytestring
import qualified Data.ByteString.Unsafe as BU    --bytestring
import qualified Data.Set as Set                 --containers
import qualified Data.Text as StrictT            --text
import qualified Data.Text.Encoding as E         --text
import qualified Data.Text.Lazy as T             --text

-- | The contents of Juman.dic.
newtype JumanDic = JumanDic B.ByteString

-- | Reads Juman.dic. The file is read at once, as bytes.
loadJumanDic :: FilePath -> IO JumanDic
loadJumanDic path = JumanDic <$> B.readFile path

-- | The contents of Juman.dic that are already in memory, as a dictionary.
fromByteString :: B.ByteString -> JumanDic
fromByteString = JumanDic

-- | The entries (lines split at tabs) whose headword is a substring of the sentence
-- of at most the given number of characters, in the order of the file.
lookupJumanDic :: JumanDic
                  -> Int    -- ^ The length of the longest headword to search for
                  -> T.Text -- ^ A sentence
                  -> [[T.Text]]
lookupJumanDic dic longest sentence =
  let s = T.toStrict sentence
      n = StrictT.length s
      -- the substrings from each position, the suffixes being taken one by one
      substrings = concat $ take n $ map prefixes $ iterate (StrictT.drop 1) s
      prefixes suffix = map (\len -> E.encodeUtf8 $ StrictT.take len suffix) [1 .. min longest (StrictT.length suffix)]
      -- Set.toAscList gives the headwords in the order of the bytes, which is the order of the file
      headwords = Set.toAscList $ Set.fromList substrings
  in concatMap (entriesOf dic) headwords

-- | The entries of a headword (given as UTF-8 bytes), in the order of the file.
entriesOf :: JumanDic -> B.ByteString -> [[T.Text]]
entriesOf (JumanDic bytes) headword = map decode $ takeWhile ((== headword) . keyOf) $ linesFrom $ lowerBound 0 size
  where
    size = B.length bytes
    tab = 9
    newline = 10
    keyOf = B.takeWhile (/= tab)
    decode = map (T.fromStrict . E.decodeUtf8) . B.split tab
    -- the start of the line that contains the position p
    lineStart p = maybe 0 (+ 1) $ B.elemIndexEnd newline $ BU.unsafeTake p bytes
    -- the start of the line after the one that starts at p
    nextLine p = maybe size (\i -> p + i + 1) $ B.elemIndex newline $ BU.unsafeDrop p bytes
    -- the start of the first line in [lo,hi) whose headword is not less than the headword searched for;
    -- lo is the start of a line, hi is the start of a line or the size
    lowerBound lo hi
      | lo >= hi = lo
      | otherwise =
          let mid = lineStart ((lo + hi) `div` 2) in
          if keyOf (BU.unsafeDrop mid bytes) < headword
            then lowerBound (nextLine mid) hi
            else if mid == lo then lo else lowerBound lo mid
    linesFrom p
      | p >= size = []
      | otherwise = let q = nextLine p
                        end = if q > p && BU.unsafeIndex bytes (q - 1) == newline then q - 1 else q
                    in BU.unsafeTake (end - p) (BU.unsafeDrop p bytes) : linesFrom q

-- | Whether the lines are sorted by their headword. 'lookupJumanDic' misses entries when they are not.
isSortedJumanDic :: JumanDic -> Bool
isSortedJumanDic (JumanDic bytes) = sorted $ map (B.takeWhile (/= 9)) $ B.split 10 $ dropLastNewline bytes
  where
    dropLastNewline b = case B.unsnoc b of
      Just (rest, 10) -> rest
      _ -> b
    sorted keys = and $ zipWith (<=) keys (drop 1 keys)
