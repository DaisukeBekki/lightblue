{-|
Module      : Parser.Language.Japanese.Juman.ConvertJumanDic
AI-policy   : mixed

Juman辞書ファイルをlightblueの辞書ファイルに変換し、標準出力に書く
Juman.dic: 応	98	動詞:ザ変動詞	応ずる	おうずる	ContentW	ガニ
-}

module Parser.Language.Japanese.Juman.ConvertJumanDic (
  buildJumanLexicon
  ) where

import Control.Monad (forM_,unless)      --base
import Data.IORef (newIORef,readIORef,writeIORef,modifyIORef') --base
import qualified Data.Map as M           --containers
import qualified Data.Set as Set         --containers
import qualified Data.List as L          --base
import qualified Data.Maybe as Maybe     --base
import qualified Data.Text as T          --text
import qualified Data.Text.IO as T       --text
import qualified Data.Text.Encoding as E --text
import qualified System.IO as S          --base
import qualified Data.Time as Time       --time
import Parser.Language.Japanese.Juman.ParseJumanDic (JumanWordContainer(..),jumanDicList,jumanDicPath,dicSourceName,parseJumanFile)


-- | @AI-generated
--
-- Converts the Juman dictionary files of the two data sets (see 'jumanDicList')
-- and writes the entries to the standard output. Progress is reported on the standard error.
--
-- Two entries are the same when their headword, part of speech, representative form
-- and reading agree; only the first of them is written.
-- An entry whose headword is empty (the stem of する) is not written.
--
-- The entries are written sorted by their headword, compared as UTF-8 bytes,
-- so that lightblue can find the entries of a headword by a binary search.
-- The entries of the same headword are in the order of 'jumanDicList'.
buildJumanLexicon :: FilePath    -- ^ The case frames, as written by buildCaseFrame
                     -> FilePath -- ^ The directory of JumanPP (jumanpp-dic-20160401)
                     -> FilePath -- ^ The directory of JumanDic
                     -> IO()
buildJumanLexicon caseFrameFilePath jumanppDir jumanDir = do
  start <- Time.getCurrentTime
  caseFrames <- (caseFrameMap . T.lines) <$> T.readFile caseFrameFilePath
  S.hPutStrLn S.stderr $ "Case frames loaded: " ++ show (M.size caseFrames) ++ " keys.\nParsing Juman dictionary..."
  seen <- newIORef Set.empty
  entries <- newIORef []  -- the entries to write, the last one first
  forM_ jumanDicList $ \dic@(_,relPath) -> do
    jwcs <- parseJumanFile $ jumanDicPath jumanppDir jumanDir dic
    written <- newIORef (0::Int)
    duplicates <- newIORef (0::Int)
    empties <- newIORef (0::Int)
    errors <- newIORef (0::Int)
    forM_ jwcs $ \jwc -> do
      case jwc of
        ParseError _ _ -> modifyIORef' errors (+1)
        _ -> return ()
      forM_ (encodeJWC caseFrames (dicSourceName relPath) jwc) $ \entry -> do
        let key = entryKey entry
        keys <- readIORef seen
        case () of
          _ | T.null (headwordOf entry) -> modifyIORef' empties (+1)
            | key `Set.member` keys -> modifyIORef' duplicates (+1)
            | otherwise -> do
                writeIORef seen $! Set.insert key keys
                modifyIORef' written (+1)
                modifyIORef' entries (entry:)
    w <- readIORef written
    d <- readIORef duplicates
    m <- readIORef empties
    e <- readIORef errors
    S.hPutStrLn S.stderr $ "  " ++ relPath ++ ": " ++ show w ++ " entries written, "
                           ++ show d ++ " duplicates dropped, " ++ show m ++ " with an empty headword dropped, "
                           ++ show e ++ " lines not parsed"
    unless (e == 0) $ forM_ [(err,line) | ParseError err line <- jwcs] $ \(err,line) -> do
      S.hPutStrLn S.stderr $ "    " ++ concatMap (\ch -> if ch == '\n' then " " else [ch]) err
      T.hPutStrLn S.stderr $ T.append "    " line
  -- L.sortOn is stable, so the entries of the same headword stay in the order they were read
  sorted <- (L.sortOn (E.encodeUtf8 . headwordOf) . reverse) <$> readIORef entries
  mapM_ T.putStrLn sorted
  stop <- Time.getCurrentTime
  let time = Time.diffUTCTime stop start
  S.hPutStrLn S.stderr $ "\nTotal Execution Time (buildJumanLexicon): " ++ show time

-- | @AI-generated
--
-- The part of an entry (a line of Juman.dic) by which two entries are judged to be the same:
-- the headword, the part of speech, the representative form and the reading.
entryKey :: T.Text -> T.Text
entryKey entry = case T.split (=='\t') entry of
  (midashigo:_:pos:daihyo:yomi:_) -> T.intercalate "\t" [midashigo,pos,daihyo,yomi]
  _ -> entry

-- | @AI-generated
--
-- The headword of an entry (a line of Juman.dic): its first column.
headwordOf :: T.Text -> T.Text
headwordOf = T.takeWhile (/= '\t')

-- | @AI-generated
--
-- Reads the lines of the case frame data ("走る/はしる	ガ#ガニ#ガヲ") into a map
-- from each part of the key ("走る" and "はしる") to the case frames of all the lines
-- whose key has that part, in the order of the lines.
caseFrameMap :: [T.Text] -> M.Map T.Text [T.Text]
caseFrameMap caseFrameLines = M.fromListWith (\new old -> old ++ new) $ do
  line <- caseFrameLines
  (key,frames) <- case T.split (=='\t') line of
                    (key:frames:_) -> [(key,frames)]
                    _ -> []
  part <- L.nub $ T.split (=='/') key
  return (part, T.split (=='#') frames)

-- | This function returns a text encoding 
--  (which is a format used in our Japanese parser as a lexical entry)
--  of a given JumanWordContainer. Since a single JumanWordContainer may 
--  contain multiple 'midashigo', it returns a list of thier encodings.
encodeJWC :: M.Map T.Text [T.Text] -> FilePath -> JumanWordContainer -> [T.Text]
encodeJWC jumancaseframes source (JWC pos midashigoList yomi info) = 
  -- | If "info" does not contain the representative form (=代表表記), 
  -- | the first one of the "midashigoList" is used instead.
  let daihyo = case (M.lookup "代表表記" info) of 
                Just daihyopair  -> head $ T.split (=='/') daihyopair
                Nothing -> fst $ head $ midashigoList 
      -- | If "midashigoList" does not contain the plain reading (=読み), 
      -- | we add it with a low score.
      midashigoList2 = case L.lookup yomi midashigoList of
                         Just _ -> midashigoList
                         Nothing -> midashigoList ++ [(yomi,"11")]
      -- | 見出し語は二番目以降、scoreを2ずつ下げる
      midashigoList3 = degradeScore midashigoList2 in 
  case (M.lookup "可能動詞" info) of -- | 可能動詞のエントリは辞書に登録しない
    Just _ -> []
    Nothing -> Maybe.mapMaybe (printJWC daihyo) midashigoList3 -- | 返り値
    where printJWC daihyo (midashigo,score) = 
            let (midashigo2,daihyo2,yomi2,caseframe) = 
                  case () of
                    _ | ("動詞:サ変動詞" `T.isPrefixOf` pos || "動詞:ザ変動詞" `T.isPrefixOf` pos) -> (T.init $ T.init midashigo, daihyo, yomi, findCaseFrame daihyo jumancaseframes)
                      | "動詞:" `T.isPrefixOf` pos -> (T.init midashigo, daihyo, yomi, findCaseFrame daihyo jumancaseframes)
                      | "名詞:サ変名詞" `T.isPrefixOf` pos -> (midashigo, daihyo, yomi, findCaseFrame daihyo jumancaseframes)
                      | "形容詞:イ" `T.isPrefixOf` pos -> (T.init midashigo, daihyo, yomi, T.empty)
                      | "形容詞:ナ" `T.isPrefixOf` pos -> (T.init midashigo, T.init daihyo, T.init yomi, T.empty)
                      | "形容詞:タル" `T.isPrefixOf` pos -> (T.init $ T.init midashigo, T.init $ T.init daihyo, T.init $ T.init yomi, T.empty)
                      | otherwise -> (midashigo, daihyo, yomi, T.empty) in
            if (midashigo2, pos) `L.elem` blackList
            then Nothing
            else return $ T.concat [midashigo2,"\t",T.pack $ show $ score,"\t",pos,"\t",daihyo2,"\t",yomi2,"\t",T.pack source,"\t",caseframe]
-- | JRengo and JComment are discarded (i.e. returns []).  
encodeJWC _ _ (JRengo _ _) = []
encodeJWC _ _ (JComment _) = [] --[T.concat [comment,": ",source]]
encodeJWC _ _ (ParseError _ _) = []

degradeScore :: [(T.Text,T.Text)] -> [(T.Text,Integer)]
degradeScore midashigoList = degradeScoreLoop 0 midashigoList
  where degradeScoreLoop i ml = case ml of
          [] -> []
          ((midashigo,score):ms) -> let scoreInR = 120 - 2 * (read (T.unpack score)::Integer) in -- 1.0なら100, 1.6なら88
                                    (midashigo, scoreInR - i):(degradeScoreLoop 1 ms)
--                                    (midashigo, scoreInR - i):(degradeScoreLoop (i+1) ms)

-- | The function to search and find a caseframe (from jumancaseframes) 
--   with respect to the (midashigo, daihyo) pair.
findCaseFrame :: T.Text      -- ^ 代表表記
                 -> M.Map T.Text [T.Text] -- ^ 格フレームデータ（caseFrameMap の値）。"する" -> ["ガト","ガヲ","ガニト",...]
                 -> T.Text
findCaseFrame daihyo jumancaseframes =
  case M.lookup daihyo jumancaseframes of
    Nothing -> T.empty
    Just cfs -> T.intercalate "#" $ distillList $ filter (\cf -> T.length cf <= 4) cfs
    -- ここでは単に最初の行の格フレームを取るのではなしに、代表表記が一致する行の格フレームを全部集めてリストを作り、
    -- distillListで「漉す」作業をしたものを、Juman.dicに登録している。

-- | リストから重複要素を削除
distillList :: Eq a => [a] -> [a]
distillList list = distillListLoop list [] 
  where distillListLoop from to = case from of
          [] -> to
          (x:xs) -> if x `elem` to
                       then distillListLoop xs to
                       else distillListLoop xs (x:to)

{-
-- | updateList listA listOflistB: updates listB in such a way that:
--     if some element (=b) of listOflistB is a sublist of listA, then replace b with listA
--     if some element (=b) of listOflistB is a superlist of listA, then no update.
updateList :: Eq a => [a] -> [[a]] -> [[a]]
updateList listA listOflistB = case listOflistB of
  [] -> [listA]
  (listB:listBs) -> case () of
                      _ | L.elem listA (L.subsequences listB) -> listOflistB
                        | L.elem listB (L.subsequences listA) -> updateList listA listBs
                        | otherwise -> listB:(updateList listA listBs)
-}

blackList :: [(T.Text, T.Text)] -- Juman辞書項目でCCG辞書から除きたいもののリスト
blackList = [
  --("彼","名詞:普通名詞"),
  --("彼女","名詞:普通名詞"),
  ("く","動詞:カ変動詞"),
  ("来","動詞:カ変動詞来"),
  ("やってく","動詞:カ変動詞"),
  ("おはしま","動詞:子音動詞サ行"),
  ("良","形容詞:イ形容詞イ段"),
  ("い","形容詞:イ形容詞イ段"),
  ("よ","形容詞:イ形容詞アウオ段"),
  ("異","名詞:普通名詞"),
  ("来","名詞:普通名詞"),
  ("進","名詞:普通名詞"),
  ("それ","名詞:普通名詞"),
  ("誰","名詞:普通名詞"),
  ("ティエラデントロ","名詞:普通名詞"),
  ("何","名詞:普通名詞"),
  ("なに","名詞:普通名詞"),
  ("どこ","名詞:普通名詞"),
  ("っぽい","名詞:普通名詞"),
  ("で","接続詞"),
  ("多分","副詞"),
  ("べた","副詞"),
  ("ぽい","副詞"),
  ("あまり","形容詞:ナ形容詞"),
  ("とこ","名詞:副詞的名詞"),
  ("はず","名詞:普通名詞"),
  ("筈","名詞:普通名詞"),
  ("だ","名詞:普通名詞")
  ]

