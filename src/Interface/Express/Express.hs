{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE TypeFamilies          #-}

module Interface.Express.Express (
    showExpress
  , showExpressInference
  , Browser(..)
  , WE.DisplaySetting(..)
  , WE.defaultDisplaySetting
  , WE.LexicalItemsPosition(..)
  , setDisplaySetting
  , setDisplayOptions
  , setPrewarmOptions
  , setTypeCheckProver
  ) where

import Yesod
import qualified Data.Text.Lazy as T      --text
import qualified Data.Text as TS          -- strict text for JSON
import qualified Interface.Express.Lightblue as L
import Data.List (null, find, zip7, maximumBy, sortOn, nubBy)
import qualified Interface.Express.WidgetExpress as WE
import qualified DTS.NaturalLanguageInference as NLI
import Text.Julius (juliusFile)
import  Text.Cassius (cassiusFile)
import Text.Lucius (luciusFile)
import System.Process (createProcess, shell, waitForProcess, CreateProcess(..), StdStream(..))
import Control.Concurrent (forkIO, threadDelay, myThreadId, ThreadId)
import Control.Concurrent.MVar (MVar, newEmptyMVar, tryPutMVar, readMVar, tryReadMVar)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import System.IO (hPutStrLn, stderr)
import Control.Exception (catch, IOException, try, SomeException, throwTo)
import System.Info (os)
import Data.IORef(IORef, readIORef, atomicWriteIORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Parser.CCG as CCG (Node, showScore, getLeafNodesFromNode, pf, cat, sem, score)
import qualified Parser.ChartParser as CP
import qualified Parser.LangOptions as PL (defaultJpOptions)
import qualified Parser.Language.Japanese.Lexicon as JP (purifyText)
import qualified Parser.PartialParsing as Partial
import qualified Data.Map as M
import System.Exit (exitSuccess, ExitCode(..))
import Text.Read (readMaybe)
import qualified Data.Store as Store
import qualified Data.ByteString as BS
import qualified DTS.QueryTypes as QT
import qualified DTS.DTTdeBruijn as DTT
import qualified DTS.DTTwithName as DWN
import qualified DTS.UDTTdeBruijn as UDTT
import qualified Interface.Tree as Tree
import Interface.Text (SimpleText(..))
import qualified ListT as LT (ListT, uncons, toList)
import Control.Monad (when, forM)

-- JSeM 用: 各文の N-best ノードを保持する IORef
-- [(入力文, その文に対する [CCG.Node])] を格納
-- 進捗管理用
data SentenceProgress = SentenceProgress
  { snText  :: T.Text
  , snNodes :: [CCG.Node]
  , snDone  :: Bool
  }

-- 選択された TypeCheckDiagram（文index -> diagram）
data TCSelection = TCSelection { selNodeIdx :: Int, selDiagIdx :: Int, selDiagram :: QT.DTTProofDiagram }

data TCStatus = TCNotStarted | TCInProgress | TCDone [QT.DTTProofDiagram] | TCFailed TS.Text

-- アプリケーションの状態として ParseResult を保持するための IORef を定義
{-# NOINLINE currentParseResultRef #-}
currentParseResultRef :: IORef (Maybe NLI.ParseResult)
currentParseResultRef = unsafePerformIO $ newIORef Nothing

-- | One parse tree of the sentence with its type check query and type check diagrams (parse mode)
data ParsedTree = ParsedTree
  { ptNode     :: CCG.Node
  , ptQuery    :: UDTT.TypeCheckQuery
  , ptDiagrams :: [QT.DTTProofDiagram]
  , ptQueries  :: [DTT.ProofSearchQuery] -- ^ the proof search queries launched for anaphora resolution during the type check
  }

-- | Where the computation of the parse trees is (parse mode).
-- | The page will use it to show the progress.
data ParseStage = StageParsing | StageTypeChecking | StageDone
  deriving (Eq, Show)

-- | ParseProgress stage done total: done is the number of parse trees whose type check is done,
-- | total is the number of parse trees (0 while parsing)
data ParseProgress = ParseProgress ParseStage Int Int

{-# NOINLINE currentParseProgressRef #-}
currentParseProgressRef :: IORef ParseProgress
currentParseProgressRef = unsafePerformIO $ newIORef (ParseProgress StageParsing 0 0)

-- | The parse trees of the sentence, computed only once in the background by showExpress.
-- | The handlers wait for it with readMVar. Left holds an error message.
-- | When the computation of the parse trees started
{-# NOINLINE currentParseStartRef #-}
currentParseStartRef :: IORef (Maybe UTCTime)
currentParseStartRef = unsafePerformIO $ newIORef Nothing

{-# NOINLINE currentParsedTreesVar #-}
currentParsedTreesVar :: MVar (Either TS.Text [ParsedTree])
currentParsedTreesVar = unsafePerformIO newEmptyMVar

-- | Go through the ParseResult once: parse, then type check each parse tree.
-- | (A ParseResult holds ListT IO, which runs the parser again each time it is read.)
computeParsedTrees :: NLI.ParseResult -> IO [ParsedTree]
computeParsedTrees (NLI.SentenceAndParseTrees _ parseTrees) = do
  getCurrentTime >>= atomicWriteIORef currentParseStartRef . Just
  setProgress (ParseProgress StageParsing 0 0)
  trees <- LT.toList parseTrees
  let total = length trees
  hPutStrLn stderr $ "[Express] " ++ show total ++ " parse trees found; type checking"
  -- With a prover registered by setTypeCheckProver, type check here and record the proof search queries
  mProver <- readIORef currentProverRef
  mps <- readIORef currentParseSettingRef
  parsed <- forM (zip [0..] trees) $ \(i, NLI.ParseTreeAndFelicityChecks node signtr tcq tcResults) -> do
    setProgress (ParseProgress StageTypeChecking i total)
    (diagrams, queries) <- case (mProver, mps) of
      (Just prover, Just ps) -> typeCheckRecordingQueries ps (prover typeCheckScope) signtr tcq node
      _ -> (\ds -> (map fst ds, [])) <$> LT.toList tcResults
    hPutStrLn stderr $ "[Express] type checked " ++ show (i+1) ++ "/" ++ show total
    return (ParsedTree node tcq diagrams queries)
  setProgress (ParseProgress StageDone total total)
  return parsed
  where setProgress = atomicWriteIORef currentParseProgressRef
computeParsedTrees _ = do
  atomicWriteIORef currentParseProgressRef (ParseProgress StageDone 0 0)
  return []

-- | Wait until the parse trees are computed
waitParsedTrees :: IO (Either TS.Text [ParsedTree])
waitParsedTrees = readMVar currentParsedTreesVar

{-# NOINLINE currentDiscourseNodesRef #-}
currentDiscourseNodesRef :: IORef (Maybe [SentenceProgress])
currentDiscourseNodesRef = unsafePerformIO $ newIORef Nothing

-- TypeCheck 設定・状態
-- prover は ProofScope を受け取る前の形で持ち、型検査と含意の探索でそれぞれ ProofScope を渡して使う。
{-# NOINLINE currentProverRef #-}
currentProverRef :: IORef (Maybe (QT.ProofScope -> QT.Prover))
currentProverRef = unsafePerformIO $ newIORef Nothing

-- | @AI-generated
-- | The ProofScope for the type check: all proofs, so that every reading of an anaphora is kept.
typeCheckScope :: QT.ProofScope
typeCheckScope = QT.AllProof

-- | @AI-generated
-- | The ProofScope for the entailment search, given by CP.proofScope (--proofscope).
-- | It is fixed within one run, so every entry of proofCacheRef is searched with the same scope.
{-# NOINLINE currentProofScopeRef #-}
currentProofScopeRef :: IORef QT.ProofScope
currentProofScopeRef = unsafePerformIO $ newIORef QT.FirstProofOnly

{-# NOINLINE currentBaseSignatureRef #-}
currentBaseSignatureRef :: IORef DTT.Signature
currentBaseSignatureRef = unsafePerformIO $ newIORef []

{-# NOINLINE currentBaseContextRef #-}
currentBaseContextRef :: IORef DTT.Context
currentBaseContextRef = unsafePerformIO $ newIORef []

{-# NOINLINE currentNProofRef #-}
currentNProofRef :: IORef Int
currentNProofRef = unsafePerformIO $ newIORef 1

-- | The ParseSetting given on the command line (language options, morphological analyzer,
-- node filter, beam width). The handlers that parse a part of the sentence again use it,
-- and so do the type checks (through NLI.typeCheckOneSentence: nTypeCheck, verbose).
{-# NOINLINE currentParseSettingRef #-}
currentParseSettingRef :: IORef (Maybe CP.ParseSetting)
currentParseSettingRef = unsafePerformIO $ newIORef Nothing

-- | Set the ParseSetting used when a part of the sentence is parsed again.
setParseSetting :: CP.ParseSetting -> IO ()
setParseSetting ps = atomicWriteIORef currentParseSettingRef (Just ps)

{-# NOINLINE currentTCStateRef #-}
currentTCStateRef :: IORef (M.Map (Int,Int) TCStatus)
currentTCStateRef = unsafePerformIO $ newIORef M.empty

{-# NOINLINE currentTCSelectionRef #-}
currentTCSelectionRef :: IORef (M.Map Int TCSelection)
currentTCSelectionRef = unsafePerformIO $ newIORef M.empty

-- Proof search state
{-# NOINLINE currentPSQPosRef #-}
currentPSQPosRef :: IORef (Maybe DTT.ProofSearchQuery)
currentPSQPosRef = unsafePerformIO $ newIORef Nothing

{-# NOINLINE currentPSQNegRef #-}
currentPSQNegRef :: IORef (Maybe DTT.ProofSearchQuery)
currentPSQNegRef = unsafePerformIO $ newIORef Nothing

{-# NOINLINE currentPSPosRef #-}
currentPSPosRef :: IORef [QT.DTTProofDiagram]
currentPSPosRef = unsafePerformIO $ newIORef []

{-# NOINLINE currentPSNegRef #-}
currentPSNegRef :: IORef [QT.DTTProofDiagram]
currentPSNegRef = unsafePerformIO $ newIORef []

-- ProofSearch cache (for prewarm/lookup)
data PSCacheEntry = PSCacheEntry
  { cachePos     :: [QT.DTTProofDiagram]
  , cacheNeg     :: [QT.DTTProofDiagram]
  , cachePosDone :: Bool
  , cacheNegDone :: Bool
  , cacheCtxHashes :: [BS.ByteString]
  , cacheExtraHashes :: [BS.ByteString]
  }

emptyCacheEntry :: PSCacheEntry
emptyCacheEntry = PSCacheEntry [] [] False False [] []

{-# NOINLINE proofCacheRef #-}
proofCacheRef :: IORef (M.Map BS.ByteString PSCacheEntry)
proofCacheRef = unsafePerformIO $ newIORef M.empty

-- limit concurrent proofsearch tasks
{-# NOINLINE activeProofThreadsRef #-}
activeProofThreadsRef :: IORef Int
activeProofThreadsRef = unsafePerformIO $ newIORef 0

-- global halt: stop broad prewarm once any proof is found
{-# NOINLINE prewarmHaltRef #-}
prewarmHaltRef :: IORef Bool
prewarmHaltRef = unsafePerformIO $ newIORef False

-- configurable: prewarm top-k and concurrency
{-# NOINLINE currentPrewarmTopKRef #-}
currentPrewarmTopKRef :: IORef Int
currentPrewarmTopKRef = unsafePerformIO $ newIORef 3

{-# NOINLINE currentPrewarmParallelRef #-}
currentPrewarmParallelRef :: IORef Int
currentPrewarmParallelRef = unsafePerformIO $ newIORef 2

setPrewarmOptions :: Int -> Int -> IO ()
setPrewarmOptions k par = do
  atomicWriteIORef currentPrewarmTopKRef (max 1 k)
  atomicWriteIORef currentPrewarmParallelRef (max 1 par)

-- schedule with concurrency limit
scheduleLimited :: IO () -> IO ()
scheduleLimited action = do
  let waitLoop = do
        lim <- readIORef currentPrewarmParallelRef
        cur <- readIORef activeProofThreadsRef
        if cur >= lim then threadDelay 200000 >> waitLoop else return ()
  waitLoop
  atomicModifyIORef' activeProofThreadsRef (\x -> (x+1, ()))
  _ <- forkIO $ do
    catch action (const (return ()) :: SomeException -> IO ())
    atomicModifyIORef' activeProofThreadsRef (\x -> (max 0 (x-1), ()))
    return ()
  return ()

-- Insert a cache entry for the key unless there is one already, in one step.
-- True if this call inserted it (and so should run the proof search for it).
-- The prewarm and the multi-path prewarm build the same keys, so checking and inserting
-- separately let both run the same search and append the same proofs twice.
claimCacheKey :: BS.ByteString -> PSCacheEntry -> IO Bool
claimCacheKey key entry = atomicModifyIORef' proofCacheRef $ \m ->
  if M.member key m then (m, False) else (M.insert key entry m, True)

-- Ensure a PSQ is being cached; if absent, start streaming results into cache
ensureCachedWithTerms :: DTT.ProofSearchQuery -> [DTT.Preterm] -> Int -> QT.Prover -> IO ()
ensureCachedWithTerms psq extraTerms nProof prover = do
  let key = Store.encode psq
      isNegQ = case psq of
                 DTT.ProofSearchQuery _ _ t -> case t of
                   DTT.Pi _ DTT.Bot -> True
                   _                -> False
  halted <- readIORef prewarmHaltRef
  when halted (return ())
  let ctxHashes = case psq of
                    DTT.ProofSearchQuery _ ctx _ -> map Store.encode ctx
      extraHashes = map Store.encode extraTerms
  claimed <- claimCacheKey key emptyCacheEntry { cacheCtxHashes = ctxHashes, cacheExtraHashes = extraHashes }
  when claimed $ do
    -- run POS/NEG depending on query's goal (we don't know here; run once)
    _ <- scheduleLimited $ do
      let loop l updDone updList = do
            m <- LT.uncons l
            case m of
              Nothing -> atomicModifyIORef' proofCacheRef (\m0 ->
                           let ce = M.findWithDefault emptyCacheEntry key m0
                               ce' = updDone ce
                           in (M.insert key ce' m0, ()))
              Just (d, rest) -> do
                atomicModifyIORef' proofCacheRef (\m0 ->
                  let ce = M.findWithDefault emptyCacheEntry key m0
                      ce' = updList ce d
                  in (M.insert key ce' m0, ()))
            -- stop after first found (one is enough)
            atomicWriteIORef prewarmHaltRef True
            atomicModifyIORef' proofCacheRef (\m0 ->
              let ce = M.findWithDefault emptyCacheEntry key m0
                  ce' = updDone ce
              in (M.insert key ce' m0, ()))
            return ()
      if isNegQ
        then loop (NLI.takeNbest nProof (prover psq))
                  (\e -> e { cacheNegDone = True })
                  (\e d -> e { cacheNeg = cacheNeg e ++ [d] })
        else loop (NLI.takeNbest nProof (prover psq))
                  (\e -> e { cachePosDone = True })
                  (\e d -> e { cachePos = cachePos e ++ [d] })
    return ()

ensureCached :: DTT.ProofSearchQuery -> Int -> QT.Prover -> IO ()
ensureCached psq nProof prover = ensureCachedWithTerms psq [] nProof prover

-- Only ensure cache entry exists and record extra term hashes (no proving)
addTermsToCache :: DTT.ProofSearchQuery -> [DTT.Preterm] -> IO ()
addTermsToCache psq extra = do
  let key = Store.encode psq
      ctxHashes = case psq of
                    DTT.ProofSearchQuery _ ctx _ -> map Store.encode ctx
      extraHashes = map Store.encode extra
  atomicModifyIORef' proofCacheRef (\m0 ->
    let base = emptyCacheEntry { cacheCtxHashes = ctxHashes, cacheExtraHashes = extraHashes }
        upd e = e { cacheCtxHashes = cacheCtxHashes e ++ ctxHashes
                  , cacheExtraHashes = cacheExtraHashes e ++ extraHashes
                  }
    in (M.insertWith (\new old -> upd old) key base m0, ()))
{-# NOINLINE currentPSDonePosRef #-}
currentPSDonePosRef :: IORef Bool
currentPSDonePosRef = unsafePerformIO $ newIORef False

{-# NOINLINE currentPSDoneNegRef #-}
currentPSDoneNegRef :: IORef Bool
currentPSDoneNegRef = unsafePerformIO $ newIORef False

-- 表示設定を保持する IORef
{-# NOINLINE currentDisplaySettingRef #-}
currentDisplaySettingRef :: IORef WE.DisplaySetting
currentDisplaySettingRef = unsafePerformIO $ newIORef WE.defaultDisplaySetting

{-# NOINLINE mainThreadIdRef #-}
mainThreadIdRef :: IORef (Maybe ThreadId)
mainThreadIdRef = unsafePerformIO $ newIORef Nothing

setDisplaySetting :: WE.DisplaySetting -> IO ()
setDisplaySetting dsp = atomicWriteIORef currentDisplaySettingRef dsp

-- | Helper: set by CLI options without importing WidgetExpress from caller
setDisplayOptions :: Maybe Int -> Bool -> Bool -> Bool -> IO ()
setDisplayOptions mDepth noShowCat noShowSem leafVert = do
  let base = WE.defaultDisplaySetting
      base' = maybe base (\d -> base { WE.defaultExpandDepth = d }) mDepth
      base'' = if noShowCat then base' { WE.showCat = False } else base'
      base''' = if noShowSem then base'' { WE.showSem = False } else base''
      dsp = base''' { WE.leafVertical = leafVert }
  setDisplaySetting dsp

data App = App

-- parse mode 用: TypeCheck に用いる prover と設定を登録する。
-- showExpress の前に登録すると、構文木ごとの TypeCheck の途中で prover に渡された ProofSearchQuery が記録される。
setTypeCheckProver :: CP.ParseSetting -> (QT.ProofScope -> QT.Prover) -> IO ()
setTypeCheckProver ps prover = do
  atomicWriteIORef currentProverRef (Just prover)
  setParseSetting ps

-- prover に渡された ProofSearchQuery を IORef に記録してから、 prover に渡す
recordingProver :: IORef [DTT.ProofSearchQuery] -> QT.Prover -> QT.Prover
recordingProver ref prover psq = do
  lift $ atomicModifyIORef' ref (\qs -> (qs ++ [psq], ()))
  prover psq

-- 構文木を型検査し、証明図と ProofSearchQuery を返す。
-- 型検査は NLI.typeCheckOneSentence（NLI.parseWithTypeCheck と同じ手順）に、記録用の prover を渡して行う。
-- signtr は NLI.ParseTreeAndFelicityChecks が持つ（構文木の分を足した後の）signature、文脈は tcq のもの。
typeCheckRecordingQueries :: CP.ParseSetting -> QT.Prover -> DTT.Signature -> UDTT.TypeCheckQuery -> CCG.Node -> IO ([QT.DTTProofDiagram], [DTT.ProofSearchQuery])
typeCheckRecordingQueries ps prover signtr tcq node = do
  ref <- newIORef []
  let UDTT.Judgment _ ctx _ _ = tcq
      (_, _, tcDiagrams) = NLI.typeCheckOneSentence ps (recordingProver ref prover) signtr ctx node
  diags <- LT.toList tcDiagrams
  queries <- readIORef ref
  return (diags, nubBy (\a b -> Store.encode a == Store.encode b) queries)

-- 文の signature を足した後の signature。NLI.typeCheckOneSentence と同じ足し方にして、
-- 事前探索と /proofsearch とで ProofSearchQuery（キャッシュのキー）が一致するようにする。
extendSignature :: CP.ParseSetting -> QT.Prover -> DTT.Signature -> CCG.Node -> DTT.Signature
extendSignature ps prover signtr node =
  let (signtr', _, _) = NLI.typeCheckOneSentence ps prover signtr [] node in signtr'

-- /parsing での表示用に、記録された ProofSearchQuery に保存ボタンや Signature トグルに必要な情報を付ける
data AnaphoraQueryView = AnaphoraQueryView
  { aqIdx    :: Int                   -- ^ タブ内での通し番号（1 始まり）
  , aqKey    :: TS.Text               -- ^ toggleSignature 用の要素 id のサフィックス
  , aqQuery  :: DWN.ProofSearchQuery
  , aqSig    :: DWN.Signature
  , aqParams :: [(TS.Text, TS.Text)]  -- ^ 保存用 URL のクエリパラメータ
  }

anaphoraQueryViews :: Int -> [DTT.ProofSearchQuery] -> [AnaphoraQueryView]
anaphoraQueryViews tabNum psqs =
  [ AnaphoraQueryView
      { aqIdx    = i
      , aqKey    = TS.pack ("anaphora-" ++ show tabNum ++ "-" ++ show i)
      , aqQuery  = psqWN
      , aqSig    = sigWN
      , aqParams = [("tab", TS.pack (show tabNum)), ("idx", TS.pack (show i))]
      }
  | (i, psq) <- zip [1..] psqs
  , let psqWN@(DWN.ProofSearchQuery sigWN _ _) = DWN.fromDeBruijnProofSearchQuery psq
  ]


mkYesod "App" [parseRoutes|
/parsing ParsingR GET
/parsing/progress ParsingProgressR GET
/inference InferenceR GET
/inference/progress InfProgressR GET
/inference/col InfColR GET
/inference/typecheck InfTypecheckStartR GET
/inference/typecheck/result InfTypecheckResultR GET
/inference/typecheck/select InfTypecheckSelectR GET
/proofsearch ProofSearchR GET
/proofsearch/progress ProofProgressR GET
/proofsearch/list ProofListR GET
/proofsearch/query ProofQueryR GET
/proofsearch/query/bin ProofQueryBinR GET
/proofsearch/start ProofStartR GET
/span SpanR GET
/span/node NodeR GET
/parsing/anaphora/query/bin AnaphoraQueryBinR GET
/proofcache/progress ProofCacheProgressR GET
/proofcache/marks ProofCacheMarksR GET
/export/sem ExportSemR GET
/export/sem/text ExportSemTextR GET
/export/node ExportNodeR GET
/error ErrorR GET
/shutdown ShutdownR GET
|]

instance Yesod App

-- | Browser selection for Express
data Browser = BrowserDefault | BrowserChrome | BrowserFirefox
  deriving (Show, Eq)

-- | The shell command that opens the given URL in the chosen browser
openBrowserCommand :: Maybe Browser -> String -> String
openBrowserCommand mBrowser url =
  case os of
    "darwin" ->
      case mBrowser of
        Just BrowserChrome  -> "open -a \"Google Chrome\" " ++ url
        Just BrowserFirefox -> "open -a \"Firefox\" " ++ url
        _                   -> "open " ++ url
    "linux"  ->
      case mBrowser of
        Just BrowserChrome  -> "google-chrome " ++ url ++ " || google-chrome-stable " ++ url ++ " || chromium " ++ url ++ " || chromium-browser " ++ url ++ " || xdg-open " ++ url
        Just BrowserFirefox -> "firefox " ++ url ++ " || xdg-open " ++ url
        _                   -> "xdg-open " ++ url
    "mingw32" ->
      case mBrowser of
        Just BrowserChrome  -> "start chrome " ++ url
        Just BrowserFirefox -> "start firefox " ++ url
        _                   -> "start " ++ url
    _        -> "echo 'Unsupported OS for auto-opening browser.'"

-- | Open the start page in the browser and run the server
serveExpress :: Maybe Browser -> String -> IO ()
serveExpress mBrowser startPath = do
  let port = 3000
      url = "http://localhost:" ++ show port ++ startPath
  putStrLn $ "Starting Yesod server on " ++ url
  -- The browser command must not inherit stdin: the input text may be read lazily from stdin
  -- after this point, and a child that reads stdin (e.g. xdg-open) would take it away.
  _ <- forkIO $ do
    (do (_, _, _, ph) <- createProcess (shell (openBrowserCommand mBrowser url)) { std_in = NoStream }
        ec <- waitForProcess ph
        when (ec /= ExitSuccess) $
          hPutStrLn stderr $ "Failed to open browser: " ++ show ec
      ) `catch` \e -> do
      hPutStrLn stderr $ "Failed to open browser: " ++ show (e :: IOException)
  warp port App

-- | Express for an inference: the display setting, the browser, the ParseSetting and the prover
-- | are given by the caller (lightblueMain)
showExpressInference :: WE.DisplaySetting -> Maybe Browser -> CP.ParseSetting -> (QT.ProofScope -> QT.Prover) -> DTT.Signature -> DTT.Context -> [T.Text] -> IO ()
showExpressInference dsp mBrowser ps _prover _signtr _contxt sentences = do
  tid <- myThreadId
  atomicWriteIORef mainThreadIdRef (Just tid)
  setDisplaySetting dsp

  -- TypeCheck 設定を保持
  atomicWriteIORef currentProverRef (Just _prover)
  setParseSetting ps
  atomicWriteIORef currentBaseSignatureRef _signtr
  atomicWriteIORef currentBaseContextRef _contxt
  atomicWriteIORef currentNProofRef (CP.nProof ps)
  atomicWriteIORef currentProofScopeRef (CP.proofScope ps)

  -- 逐次パース
  discourseLT <- NLI.sequentialParsing ps sentences
  let idxd = zip ([0..] :: [Int]) discourseLT
      initProgress = [ SentenceProgress txt [] False
                     | (_i,(txt,_)) <- idxd
                     ]
  atomicWriteIORef currentDiscourseNodesRef (Just initProgress)
  -- ローカル関数群
  let updateAt :: Int -> (SentenceProgress -> SentenceProgress) -> [SentenceProgress] -> [SentenceProgress]
      updateAt _ _ [] = []
      updateAt 0 f (x:xs) = f x : xs
      updateAt n f (x:xs) = x : updateAt (n-1) f xs
      appendNode :: Int -> CCG.Node -> IO ()
      appendNode idx node =
        atomicModifyIORef' currentDiscourseNodesRef $ \m ->
          case m of
            Nothing   -> (m, ())
            Just list -> (Just (updateAt idx (\sp -> sp { snNodes = snNodes sp ++ [node] }) list), ())
      markDone :: Int -> IO ()
      markDone idx =
        atomicModifyIORef' currentDiscourseNodesRef $ \m ->
          case m of
            Nothing   -> (m, ())
            Just list -> (Just (updateAt idx (\sp -> sp { snDone = True }) list), ())
      consume :: Int -> LT.ListT IO CCG.Node -> IO ()
      consume idx lst = do
        m <- LT.uncons lst
        case m of
          Nothing -> markDone idx
          Just (node, rest) -> do
            appendNode idx node
            consume idx rest
  -- 各文ごとにバックグラウンドで ListT を uncons して snNodes を追加
  mapM_ (\(idx, (_txt, lst)) -> do
            _ <- forkIO $ consume idx lst
            return ()
        ) (zip ([0..] :: [Int]) discourseLT)

  -- 事前探索
  let prewarmBest :: IO ()
      prewarmBest = do
        let waitLoop = do
              md <- readIORef currentDiscourseNodesRef
              case md of
                Nothing -> threadDelay 300000 >> waitLoop
                Just disc ->
                  if all snDone disc
                    then do
                      mProver <- readIORef currentProverRef
                      baseSig <- readIORef currentBaseSignatureRef
                      baseCtx <- readIORef currentBaseContextRef
                      nProof  <- readIORef currentNProofRef
                      scope   <- readIORef currentProofScopeRef
                      case mProver of
                        Nothing -> return ()
                        Just proverFor -> do
                          let tcProver = proverFor typeCheckScope
                              prover = proverFor scope
                          -- 各文の top-1 ノードを選択（score 降順）
                          let pickBest sp =
                                case reverse (snNodes sp) of
                                  [] -> Nothing
                                  xs -> Just $ maximumBy (\a b -> compare (CCG.score a) (CCG.score b)) xs
                              bests = map pickBest disc
                          if any (== Nothing) bests
                            then return ()
                            else do
                              -- 逐次 TypeCheck で context と signature を構築
                              let nodes = [ n | Just n <- bests ]
                              let build :: DTT.Signature -> DTT.Context -> [DTT.Preterm] -> [CCG.Node] -> IO (Maybe (DTT.Signature, DTT.Context, [DTT.Preterm]))
                                  build sigAcc ctxAcc used [] = return (Just (sigAcc, ctxAcc, used))
                                  build sigAcc ctxAcc used (n:ns) = do
                                    let (sig', _, lts) = NLI.typeCheckOneSentence ps tcProver sigAcc ctxAcc n
                                    mu <- LT.uncons lts
                                    case mu of
                                      Nothing -> return Nothing
                                      Just (d, _) -> do
                                        let t = DTT.trm (Tree.node d)
                                            ctx' = t : ctxAcc
                                        build sig' ctx' (t:used) ns
                              mres <- build baseSig baseCtx [] nodes
                              case mres of
                                Nothing -> return ()
                                Just (sigAccum, ctxAccum, usedTerms) -> do
                                  let typ  = case ctxAccum of { (t:_) -> t; [] -> DTT.Bot }
                                      rest = case ctxAccum of { (_:xs) -> xs; [] -> [] }
                                      (psqPos, psqNeg) = NLI.buildPSQueries sigAccum rest typ
                                      keyPos = Store.encode psqPos
                                      keyNeg = Store.encode psqNeg
                                  -- 既存キャッシュがなければ流し込む
                                  -- extra に使用済み図の項を渡す（照合用）
                                  claimedPos <- claimCacheKey keyPos emptyCacheEntry { cacheExtraHashes = map Store.encode usedTerms }
                                  when claimedPos $ do
                                    _ <- scheduleLimited $ do
                                      let loop l = do
                                            m <- LT.uncons l
                                            case m of
                                              Nothing -> atomicModifyIORef' proofCacheRef (\m0 ->
                                                            let ce = M.findWithDefault emptyCacheEntry keyPos m0
                                                                ce' = ce { cachePosDone = True }
                                                            in (M.insert keyPos ce' m0, ()))
                                              Just (d, restL) -> do
                                                atomicModifyIORef' proofCacheRef (\m0 ->
                                                  let ce = M.findWithDefault emptyCacheEntry keyPos m0
                                                      ce' = ce { cachePos = cachePos ce ++ [d] }
                                                  in (M.insert keyPos ce' m0, ()))
                                                loop restL
                                      loop (NLI.takeNbest nProof (prover psqPos))
                                    return ()
                                  claimedNeg <- claimCacheKey keyNeg emptyCacheEntry { cacheExtraHashes = map Store.encode usedTerms }
                                  when claimedNeg $ do
                                    _ <- scheduleLimited $ do
                                      let loop l = do
                                            m <- LT.uncons l
                                            case m of
                                              Nothing -> atomicModifyIORef' proofCacheRef (\m0 ->
                                                            let ce = M.findWithDefault emptyCacheEntry keyNeg m0
                                                                ce' = ce { cacheNegDone = True }
                                                            in (M.insert keyNeg ce' m0, ()))
                                              Just (d, restL) -> do
                                                atomicModifyIORef' proofCacheRef (\m0 ->
                                                  let ce = M.findWithDefault emptyCacheEntry keyNeg m0
                                                      ce' = ce { cacheNeg = cacheNeg ce ++ [d] }
                                                  in (M.insert keyNeg ce' m0, ()))
                                                loop restL
                                      loop (NLI.takeNbest nProof (prover psqNeg))
                                    return ()
                    else threadDelay 300000 >> waitLoop
        waitLoop
  _ <- forkIO prewarmBest
  return ()

  -- 複数経路探索
  _ <- forkIO $ do
    let waitAllParsed = do
          md <- readIORef currentDiscourseNodesRef
          case md of
            Nothing -> threadDelay 300000 >> waitAllParsed
            Just disc -> if all snDone disc then return () else threadDelay 300000 >> waitAllParsed
    waitAllParsed
    mProver <- readIORef currentProverRef
    baseSig <- readIORef currentBaseSignatureRef
    baseCtx <- readIORef currentBaseContextRef
    nProof  <- readIORef currentNProofRef
    scope   <- readIORef currentProofScopeRef
    kTop <- readIORef currentPrewarmTopKRef
    case mProver of
      Nothing -> return ()
      Just proverFor -> do
        let tcProver = proverFor typeCheckScope
            prover = proverFor scope
        Just disc <- readIORef currentDiscourseNodesRef
        -- 各文で score 降順に top-k を選択
        let topNodesPerSentence :: [[CCG.Node]]
            topNodesPerSentence = map (take kTop . reverse . sortOn CCG.score . snNodes) disc
        let total = length topNodesPerSentence
        let build sigAcc ctxAcc idx = 
              if idx >= total
                then do
                  let typ  = case ctxAcc of { (t:_) -> t; [] -> DTT.Bot }
                      rest = case ctxAcc of { (_:xs) -> xs; [] -> [] }
                      (psqPos, psqNeg) = NLI.buildPSQueries sigAcc rest typ
                  ensureCached psqPos nProof prover
                  ensureCached psqNeg nProof prover
                else do
                  let nodesHere = topNodesPerSentence !! idx
                  mapM_ (\n -> do
                           let (sig', _, lts) = NLI.typeCheckOneSentence ps tcProver sigAcc ctxAcc n
                           diags <- LT.toList lts
                           mapM_ (\d -> do
                                   let ctx' = (DTT.trm (Tree.node d)) : ctxAcc
                                   build sig' ctx' (idx+1)
                                 ) diags
                        ) nodesHere
        build baseSig baseCtx 0
  return ()

  serveExpress mBrowser "/inference"

getInferenceR :: Handler Html
getInferenceR = do
  -- 逐次パースを取得
  mDisc <- liftIO $ readIORef currentDiscourseNodesRef
  case mDisc of
    Nothing -> defaultLayout $ do
      [whamlet|
        <div class="error-message">
          <p>No discourse parsed yet. Please (re)start with JSeM express.
      |]
      myDesign
      myFunction
    Just discourse -> do
      dsp <- liftIO $ readIORef currentDisplaySettingRef
      sel <- liftIO $ readIORef currentTCSelectionRef
      let isAllowed s = all (\i -> i <= 0 || M.member i sel) [s-1]
          selNodeIdxFor :: Int -> Int
          selNodeIdxFor s = case M.lookup s sel of
                              Just s' | selNodeIdx s' > 0 -> selNodeIdx s'
                              _ -> 0
      let enumerated = zip ([1..] :: [Int]) discourse
          enumeratedWithNodes :: [(Int, SentenceProgress, [(Int, CCG.Node)])]
          enumeratedWithNodes =
            [ (sidx, sp, Prelude.zip [1..] (snNodes sp))
            | (sidx, sp) <- enumerated
            ]
          nTotal :: Int
          nTotal = length discourse
          prefixFor :: Int -> TS.Text
          prefixFor i = if i == nTotal then "Hypothesis: " else TS.pack ("Premise" ++ show i ++ ": ")
          -- checked = hidden (the same toggles as the parsing view)
          catChecked = not (WE.showCat dsp)
          semChecked = not (WE.showSem dsp)
      -- カラム表示: 各入力文を1カラムとして、その下に nparse 個の Node を表示
      defaultLayout $ do
        [whamlet|
          <div class="inference-container" #inference-view>
            <!-- The precompute status (filled by express.julius: initPrecomputeIndicator), the cat/sem toggles and the shutdown button in one bar -->
            <div #inf-precompute-status .inf-precompute-status>
              <span>
                <span #inf-precompute-text>Precompute: starting...
                <span #inf-outcome .ps-outcome .ps-outcome-pending style="margin-left: 6px;">Searching...
              <span .inf-status-right>
                <span .toggle-group>
                  <label for="cat-toggle" id="catbtn" class="toggle">cat
                  <label for="sem-toggle" id="sembtn" class="toggle">sem
                <a href=@{ShutdownR} .btn-shutdown>終了
            <input type="checkbox" id="cat-toggle" :catChecked:checked/>
            <input type="checkbox" id="sem-toggle" :semChecked:checked/>
            <div #inference-grid>
              $forall (sidx, sp, nodesZ) <- enumeratedWithNodes
                <div .inf-col data-sidx=#{sidx}>
                  <div .inf-col-head>
                    <span .inf-head-title>#{prefixFor sidx}#{T.toStrict (snText sp)}
                    $if sidx == nTotal
                      $with hasSel <- M.member sidx sel
                        <span .inf-head-actions>
                          $if hasSel
                            <button .btn .btn-select onclick="goProofsearch()">proofsearch
                          $else
                            <button .btn .btn-select .is-disabled aria-disabled=true data-disabled=1 title="入力文のTypeCheckDiagramを選択してください。">proofsearch
                  <div .inf-col-body>
                    $if null (snNodes sp)
                      <div .span-preview-loading>loading...
                    $else
                      $forall (nidx, node) <- nodesZ
                        <div .inf-node-item :nidx == selNodeIdxFor sidx:.selected>
                          <div .inf-node-score>score: #{T.toStrict $ CCG.showScore node}
                          <div .inf-node-actions>
                            $if isAllowed sidx
                              <button .btn .btn-run data-sidx=#{sidx} onclick="startTypecheck(this)">typecheck
                            $else
                              <button .btn .btn-run .is-disabled aria-disabled=true data-disabled=1 data-sidx=#{sidx} title="前文のTypeCheckDiagramを選択してください。">typecheck
                          <div class="tab-node-content">
                            <div .tab-node-inner>^{WE.widgetizeWith dsp node}
                          <div .inf-node-tc .tc-holder>
                    $if not (snDone sp)
                      <div .span-preview-loading>loading...
        |]
        myDesign
        myFunction

-- 進捗の簡易JSON（全カラムが完了したか）
getInfProgressR :: Handler Value
getInfProgressR = do
  mDisc <- liftIO $ readIORef currentDiscourseNodesRef
  case mDisc of
    Nothing -> return $ object ["allDone" .= True]
    Just disc -> return $ object ["allDone" .= all snDone disc]

-- 各カラム（文インデックスごと）の現在ノードをHTMLスニペットで返す
getInfColR :: Handler Html
getInfColR = do
  mDisc <- liftIO $ readIORef currentDiscourseNodesRef
  mSent <- lookupGetParam "sent"
  let parseInt :: TS.Text -> Maybe Int
      parseInt = readMaybe . TS.unpack
      sIdx = maybe 1 id (mSent >>= parseInt)
      s0 = sIdx - 1
      (!!?) :: [a] -> Int -> Maybe a
      (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)
  case mDisc >>= (!!? s0) of
    Nothing -> return [shamlet|<div .span-preview-loading>loading...|]
    Just sp -> do
      dsp <- liftIO $ readIORef currentDisplaySettingRef
      sel <- liftIO $ readIORef currentTCSelectionRef
      let isAllowed s = all (\i -> i <= 0 || M.member i sel) [s-1]
          selNodeIdxForThis :: Int
          selNodeIdxForThis = case M.lookup sIdx sel of
                                Just s | selNodeIdx s > 0 -> selNodeIdx s
                                _ -> 0
          enumeratedNodes :: [(Int, CCG.Node)]
          enumeratedNodes = Prelude.zip ([1..] :: [Int]) (snNodes sp)
          totalSentences :: Int
          totalSentences = maybe 0 length mDisc
          hasSelFinal :: Bool
          hasSelFinal = M.member sIdx sel
      defaultLayout $ do
        if null (snNodes sp)
          then [whamlet|<div .span-preview-loading>loading...|]
          else do
            [whamlet|
              $forall (nidx, node) <- enumeratedNodes
                <div .inf-node-item :nidx == selNodeIdxForThis:.selected>
                  <div .inf-node-score>score: #{T.toStrict $ CCG.showScore node}
                  <div .inf-node-actions>
                    $if isAllowed sIdx
                      <button .btn .btn-run data-sidx=#{sIdx} onclick="startTypecheck(this)">typecheck
                    $else
                      <button .btn .btn-run .is-disabled aria-disabled=true data-disabled=1 data-sidx=#{sIdx} title="前文のTypeCheckDiagramを選択してください。">typecheck
                  <div class="tab-node-content">
                    <div .tab-node-inner>^{WE.widgetizeWith dsp node}
                  <div .inf-node-tc .tc-holder>
            |]
        when (not $ snDone sp) $
          [whamlet|<div .span-preview-loading>loading...|]


-- printExpressInterface を showExpress に変更し、ParseResult を引数に取る
-- | Express for a parse result: the display setting, the browser and the ParseSetting
-- | are given by the caller (lightblueMain)
showExpress :: WE.DisplaySetting -> Maybe Browser -> CP.ParseSetting -> NLI.ParseResult -> IO ()
showExpress dsp mBrowser ps initialParseResult = do
  tid <- myThreadId
  atomicWriteIORef mainThreadIdRef (Just tid)
  -- 初期ParseResultをIORefに保存
  atomicWriteIORef currentParseResultRef (Just initialParseResult)
  setDisplaySetting dsp
  setParseSetting ps
  -- Compute the parse trees once, in the background, while the server starts
  _ <- forkIO $ do
    r <- try (computeParsedTrees initialParseResult)
    _ <- tryPutMVar currentParsedTreesVar $ case r of
           Right trees -> Right trees
           Left e -> Left (TS.pack $ show (e :: SomeException))
    return ()

  serveExpress mBrowser "/parsing"

getErrorR :: Handler Html
getErrorR = do
  defaultLayout $ do
    [whamlet|
      <div style="padding:16px">
        <h1>Error
        <p>Invalid request
    |]

getShutdownR :: Handler Html
getShutdownR = do
  mTid <- liftIO $ readIORef mainThreadIdRef
  case mTid of
    Just tid -> liftIO $ forkIO (threadDelay 100000 >> throwTo tid ExitSuccess) >> return ()
    Nothing  -> return ()
  defaultLayout $ do
    setTitle "lightblue: shut down"
    [whamlet|
      <div style="max-width:640px; margin:80px auto; text-align:center; font-family:Arial, sans-serif;">
        <h2>The server has been shut down.
        <p>You can close this tab.
    |]

getParsingR :: Handler Html
getParsingR = do
     -- IORef から ParseResult を読み込む
     mpr <- liftIO $ readIORef currentParseResultRef
     case mpr of
        Nothing -> do
          -- 初期値が設定されていない場合はエラーメッセージを表示
          defaultLayout $ do
            [whamlet|
              <div class="error-message">
                <p>ParseResult is not set...
            |]
        Just pr -> do
          let text_sen = case pr of
                           NLI.SentenceAndParseTrees sentence _ -> sentence
                           _ -> T.empty
          -- While the parse trees are being computed, show the progress page instead
          mDone <- liftIO $ tryReadMVar currentParsedTreesVar
          when (maybe True (const False) mDone) $ parsingInProgressPage text_sen >>= sendResponse
          -- The parse trees computed once by showExpress
          eTrees <- liftIO waitParsedTrees
          let trees = either (const []) id eTrees
              nodes = map ptNode trees
          case eTrees of
            Left err -> liftIO $ hPutStrLn stderr $ "[Express] parsing failed: " ++ TS.unpack err
            Right _ -> return ()

          -- 各 node ごとの葉ノードを取得
          let leafNodesList = map CCG.getLeafNodesFromNode nodes

          let scores = Prelude.map CCG.showScore nodes

          -- タブ数はノード数に合わせる
          let numTabs = Prelude.length nodes
          let tabs = [1..numTabs]

          -- tabs個のType Check Query と Type Check Diagram
          let tcqs = map ptQuery trees
              tcds = map ptDiagrams trees
              -- 照応解決用の ProofSearchQuery
              anaphoraViews = zipWith anaphoraQueryViews tabs (map ptQueries trees)

          let tcdLengths = Prelude.map Prelude.length tcds
          liftIO $ putStrLn $ "length: " ++ show tcdLengths

          let tabClasses = Prelude.map (\tcdList -> if Data.List.null tcdList then "tab-label error" :: T.Text else "tab-label" :: T.Text) tcds
          
          -- 表示設定（CLI等から設定された値を参照）
          dsp <- liftIO $ readIORef currentDisplaySettingRef
          let catChecked = not (WE.showCat dsp)
          let semChecked = not (WE.showSem dsp)
          -- Lexical Items are hidden at first (checked = hidden); with --lexicalPos none
          -- the section is not output, so the lex button is not shown either
          let lexShown = WE.lexicalItemsPosition dsp /= WE.LexNone

          defaultLayout $ do
            [whamlet|
              <div id="parsing-view" style="display:block;">
                <div class="header">
                  <div class="parsing-content">
                    <div class="sentence-line">sentence: <span id="sentence-text">#{text_sen}</span>
                    <div class="span-controls">
                      <input id="span-surface" type="text" placeholder="部分文字列をドラッグ選択">
                      <input id="span-beam" type="number" value="32" min="1" max="256">
                      <select id="span-results"></select>
                      <span id="span-status"></span>
                    <div class="toggle-group">
                      $if lexShown
                        <label for="lex-toggle" id="lexbtn" class="toggle">lex
                      <label for="cat-toggle" id="catbtn" class="toggle">cat
                      <label for="sem-toggle" id="sembtn" class="toggle">sem
                      <a href=@{ShutdownR} class="btn-shutdown">終了

                $if lexShown
                  <input type="checkbox" id="lex-toggle" checked/>
                <input type="checkbox" id="cat-toggle" :catChecked:checked/>
                <input type="checkbox" id="sem-toggle" :semChecked:checked/>

                <div id="span-preview-title" class="span-preview-title">
                <div id="span-preview-list" class="span-preview-list">

                <div class="container-tab">
                  <div .tab-wrap>
                    $forall (tabNum, node, tcq, tcdList, tabClass, score, (leafNodes, aqs)) <- Data.List.zip7 tabs nodes tcqs tcds tabClasses scores (zip leafNodesList anaphoraViews)
                      <input id="TAB-#{tabNum}" type="radio" name="TAB" class="tab-switch" :tabNum == 1:checked>
                      <label for="TAB-#{tabNum}" class=#{tabClass}>#{tabNum} (score: #{score})
                      <div class="tab-content">
                        $if WE.lexicalItemsPosition dsp == WE.LexTop
                          <div class="panel tab-leaves">
                            <h2>Lexical Items
                            <div .leaf-node-list :WE.leafVertical dsp:.vertical>
                              $forall leaf <- leafNodes
                                <div .leaf-node-item>^{WE.widgetizeWith dsp leaf}
                        <div class="panel">
                          <div class="tab-node">
                            <h1>Syntactic Structures
                          <div class="tab-node-content">
                            <div .tab-node-inner>^{WE.widgetizeWith dsp node}
                        <div class="panel tab-tcq">
                          <h1>Type Check Query
                          <div class="tab-tcq-content">^{WE.widgetizeWith dsp tcq}
                        <div class="panel tab-tcd">
                          <h1>Type Check Diagram
                          $if Data.List.null tcdList
                            <p .error-message>⚠️ Type Check Failed... ⚠️
                          $else
                            <div class="tab-tcds-content">
                              <div .tab-tcds-inner>^{Prelude.mapM_ (WE.widgetizeWith dsp) $ tcdList}
                        <div class="panel tab-psq">
                          <h1>Proof Search Query (Anaphora Resolution)
                          $if Data.List.null aqs
                            <p .tab-psq-empty>No proof search was launched during type checking.
                          $else
                            $forall aq <- aqs
                              <div .ps-section .tab-psq-item>
                                <div .ps-title>
                                  <span .ps-badge .ps-badge-anaphora>Query #{aqIdx aq}
                                  <a .btn .btn-save href=@?{(AnaphoraQueryBinR, aqParams aq)} download>保存
                                <div .tab-psq-body>
                                  <div class="tab-tcq-content-inference">^{WE.widgetizeWith dsp (aqQuery aq)}
                                  <div .ps-sig>
                                    <button type="button" .btn id="ps-sig-btn-#{aqKey aq}" onclick="toggleSignature('#{aqKey aq}')">Show Signature
                                    <div .ps-sig-body id="ps-sig-body-#{aqKey aq}" style="display: none">
                                      $if Data.List.null (aqSig aq)
                                        <span .ps-sig-empty>(empty)
                                      $else
                                        <div class="tab-tcq-content-inference">^{WE.widgetizeWith dsp (aqSig aq)}
                        $if WE.lexicalItemsPosition dsp == WE.LexBottom
                          <div class="panel tab-leaves">
                            <h2>Lexical Items
                            <div .leaf-node-list :WE.leafVertical dsp:.vertical>
                              $forall leaf <- leafNodes
                                <div .leaf-node-item>^{WE.widgetizeWith dsp leaf}
            |]
            myDesign
            myFunction
 
-- | The page shown while the parse trees are being computed.
-- | express.julius (initParsingProgress) polls /parsing/progress and reloads /parsing when they are ready.
parsingInProgressPage :: T.Text -> Handler Html
parsingInProgressPage text_sen = defaultLayout $ do
  setTitle "lightblue: parsing"
  [whamlet|
    <div #parsing-progress .parsing-progress>
      <h2>Parsing
      <p .parsing-progress-sentence>#{text_sen}
      <div .progress-track>
        <div #progress-bar .progress-bar .indeterminate>
      <p #progress-status .parsing-progress-status>Starting
  |]
  myDesign
  myFunction

-- | JSON: how far the computation of the parse trees is
getParsingProgressR :: Handler Value
getParsingProgressR = do
  ParseProgress stage done total <- liftIO $ readIORef currentParseProgressRef
  mDone <- liftIO $ tryReadMVar currentParsedTreesVar
  mStart <- liftIO $ readIORef currentParseStartRef
  now <- liftIO getCurrentTime
  let elapsed :: Double
      elapsed = maybe 0 (\t -> realToFrac (diffUTCTime now t)) mStart
      stageName :: TS.Text
      stageName = case stage of
                    StageParsing      -> "parsing"
                    StageTypeChecking -> "typecheck"
                    StageDone         -> "done"
  return $ object [ "stage" .= stageName
                  , "done" .= done
                  , "total" .= total
                  , "elapsed" .= elapsed
                  , "finished" .= maybe False (const True) mDone
                  ]

-- JSON: span parse results
getSpanR :: Handler Value
getSpanR = do
  mpr <- liftIO $ readIORef currentParseResultRef
  case mpr of
    Nothing -> return $ object ["error" .= ("ParseResult is not set" :: TS.Text)]
    Just pr -> do
      let text_sen = case pr of
                        NLI.SentenceAndParseTrees sentence _ -> sentence
                        _ -> T.empty
      mSurface <- lookupGetParam "surface"
      mStart <- lookupGetParam "start"
      mEnd <- lookupGetParam "end"
      mBeam <- lookupGetParam "beam"
      mps <- liftIO $ readIORef currentParseSettingRef
      let beam :: Int
          beam = case mBeam >>= (readMaybe . TS.unpack) of
                   Just b -> b
                   Nothing -> maybe 32 CP.beamWidth mps
      chart <- liftIO $ L.parse mps beam text_sen
      let entries = M.toList chart
          normalize :: TS.Text -> TS.Text
          normalize = TS.filter (\c -> not (c `elem` delims))
          delims :: [Char]
          delims = [' ', '　', '。', '、', '，', '．', ',', '.', '!', '！', '?', '？']
      -- Token-based span finder: substring -> (i,j)
      jpOptions <- liftIO $ maybe PL.defaultJpOptions (return . CP.langOptions) mps
      let tokens = map T.singleton $ T.unpack $ JP.purifyText jpOptions text_sen -- no morphological analysis is needed for the tokens
      let tokensN = map (normalize . T.toStrict) tokens
          nTok = length tokensN
          matchSpan :: TS.Text -> Maybe (Int,Int)
          matchSpan target
            | TS.null target = Nothing
            | otherwise =
                let go s e = if s >= nTok then Nothing
                              else if e > nTok then go (s+1) (s+2)
                              else let catse = TS.concat (take (e-s) (drop s tokensN)) in
                                   if catse == target then Just (s,e) else go s (e+1)
                in go 0 1
          pickBySurface :: TS.Text -> Maybe ((Int,Int), [CP.Node])
          pickBySurface surf =
            let target = normalize surf in
            let matches = [ (ij, ns)
                          | (ij, ns) <- entries
                          , not (null ns)
                          , let pfs = map (normalize . T.toStrict . CCG.pf) ns
                          , any (== target) pfs
                          ] in
            case matches of
              (x:_) -> Just x
              _ -> Nothing
          pickByIndex :: Int -> Int -> [((Int,Int), [a])] -> Maybe ((Int,Int), [a])
          pickByIndex i j = find (\((i',j'),_) -> i'==i && j'==j)
      chosen <- case (mStart >>= readMaybe . TS.unpack, mEnd >>= readMaybe . TS.unpack) of
                  (Just i, Just j) -> return $ pickByIndex i j entries
                  _ -> case mSurface of
                         Just surf ->
                           case matchSpan (normalize surf) of
                             Just (i,j) -> return $ pickByIndex i j entries
                             Nothing    -> return $ pickBySurface surf
                         Nothing -> return Nothing
      case chosen of
        Nothing -> do
          -- Fallback: parse the substring independently
          case mSurface of
            Nothing -> return $ object ["nodes" .= ([] :: [TS.Text]), "message" .= ("No match" :: TS.Text)]
            Just surf -> do
              subChart <- liftIO $ L.parse mps beam (T.fromStrict surf)
              let prx = Partial.extractParseResult beam subChart
              case prx of
                Partial.Failed -> return $ object ["nodes" .= ([] :: [TS.Text]), "message" .= ("No match" :: TS.Text)]
                Partial.Full ns -> do
                  let toNodeObj n = object
                        [ "pf" .= (T.toStrict $ CCG.pf n)
                        , "cat" .= (TS.pack $ show $ CCG.cat n)
                        , "score" .= (T.toStrict $ CCG.showScore n)
                        ]
                  return $ object
                    [ "pf" .= surf
                    , "nodes" .= map toNodeObj ns
                    , "subparse" .= True
                    ]
                Partial.Partial ns -> do
                  let toNodeObj n = object
                        [ "pf" .= (T.toStrict $ CCG.pf n)
                        , "cat" .= (TS.pack $ show $ CCG.cat n)
                        , "score" .= (T.toStrict $ CCG.showScore n)
                        ]
                  return $ object
                    [ "pf" .= surf
                    , "nodes" .= map toNodeObj ns
                    , "subparse" .= True
                    ]
        Just ((i,j), ns) -> do
          let toNodeObj n = object
                [ "pf" .= (T.toStrict $ CCG.pf n)
                , "cat" .= (TS.pack $ show $ CCG.cat n)
                , "score" .= (T.toStrict $ CCG.showScore n)
                ]
          return $ object
            [ "span" .= object ["start" .= i, "end" .= j]
            , "pf" .= (T.toStrict $ CCG.pf (head ns))
            , "nodes" .= map toNodeObj ns
            , "subparse" .= False
            ]


--CSS（cassius）
myDesign :: Widget
myDesign = do
    toWidget $(cassiusFile "src/Interface/Express/templates/common.cassius")
    toWidget $(cassiusFile "src/Interface/Express/templates/parsing.cassius")
    toWidget $(cassiusFile "src/Interface/Express/templates/inference.cassius")
    toWidget $(cassiusFile "src/Interface/Express/templates/proofsearch.cassius")
    toWidget $(cassiusFile "src/Interface/Express/templates/toast.cassius")
    toWidget $(luciusFile "src/Interface/Express/templates/progress.lucius")
    toWidget $(cassiusFile "src/Interface/Express/templates/panels.cassius")

-- julius file for javascript
myFunction :: Widget
myFunction = do
    toWidget $(juliusFile "src/Interface/Express/templates/express.julius")

-- Build proof search queries from current selections and show progressive page
getProofSearchR :: Handler Html
getProofSearchR = do
  mDisc <- liftIO $ readIORef currentDiscourseNodesRef
  selMap <- liftIO $ readIORef currentTCSelectionRef
  baseSig <- liftIO $ readIORef currentBaseSignatureRef
  baseCtx <- liftIO $ readIORef currentBaseContextRef
  mProver <- liftIO $ readIORef currentProverRef
  nProof <- liftIO $ readIORef currentNProofRef
  mps <- liftIO $ readIORef currentParseSettingRef
  -- reset state
  liftIO $ atomicWriteIORef currentPSQPosRef Nothing
  liftIO $ atomicWriteIORef currentPSQNegRef Nothing
  liftIO $ atomicWriteIORef currentPSPosRef []
  liftIO $ atomicWriteIORef currentPSNegRef []
  liftIO $ atomicWriteIORef currentPSDonePosRef False
  liftIO $ atomicWriteIORef currentPSDoneNegRef False
  case (mDisc, mProver, mps) of
    (Just discourse, Just prover, Just ps) -> do
      -- Build signature and context from selections
      let total = length discourse
          -- aggregate selected nodes for signature
          getNodeAt sidx = do
            let s0 = sidx - 1
            case discourse !!? s0 of
              Nothing -> Nothing
              Just sp ->
                case M.lookup sidx selMap of
                  Nothing -> Nothing
                  Just sel ->
                    let n0 = selNodeIdx sel - 1
                    in (snNodes sp) !!? n0
          -- (the same signature as the one the prewarm builds through NLI.typeCheckOneSentence)
          sigAccum = foldl (extendSignature ps (prover typeCheckScope)) baseSig [ n | i <- [1..total], Just n <- [getNodeAt i] ]
          -- build context with last chosen term at head
          ctxAccum = foldl (\acc i ->
                               case M.lookup i selMap of
                                 Just s -> (DTT.trm (Tree.node (selDiagram s))):acc
                                 Nothing -> acc) baseCtx [1..total]
      -- Only if last sentence selected
      if M.member total selMap
        then do
          let typ = case ctxAccum of
                      (t:_) -> t
                      []    -> DTT.Bot
              rest = case ctxAccum of
                       (_:xs) -> xs
                       []     -> []
              (psqPos, psqNeg) = NLI.buildPSQueries sigAccum rest typ
              enumerated :: [(Int, SentenceProgress)]
              enumerated = zip ([1..] :: [Int]) discourse
          liftIO $ atomicWriteIORef currentPSQPosRef (Just psqPos)
          liftIO $ atomicWriteIORef currentPSQNegRef (Just psqNeg)
          -- augment cache entries with full context terms so diagrams can be matched
          liftIO $ addTermsToCache psqPos ctxAccum
          liftIO $ addTermsToCache psqNeg ctxAccum
          -- Check cache and seed current results if present
          let keyPos = Store.encode psqPos
              keyNeg = Store.encode psqNeg
          mCachedPos <- liftIO $ readIORef proofCacheRef >>= \m -> return (M.lookup keyPos m)
          mCachedNeg <- liftIO $ readIORef proofCacheRef >>= \m -> return (M.lookup keyNeg m)
          case mCachedPos of
            Just ce -> do
              liftIO $ atomicWriteIORef currentPSPosRef (cachePos ce)
              liftIO $ atomicWriteIORef currentPSDonePosRef (cachePosDone ce)
            Nothing -> return ()
          case mCachedNeg of
            Just ce -> do
              liftIO $ atomicWriteIORef currentPSNegRef (cacheNeg ce)
              liftIO $ atomicWriteIORef currentPSDoneNegRef (cacheNegDone ce)
            Nothing -> return ()
          -- NOTE: 実探索の起動はページ描画後に /proofsearch/start から行う（初期レスポンスを軽くする）
          defaultLayout $ do
            [whamlet|
              <div .ps-container>
                <div .ps-header>
                  <div .ps-header-title>Proof Search
                  <div .ps-header-ctl>
                    <span #ps-outcome .ps-outcome>Searching...
                  <div .ps-sentences>
                    $forall (i, sp) <- enumerated
                      <div .ps-row>
                        <div .ps-role>
                          $if i == total
                            Hypothesis
                          $else
                            Premise #{i}
                        <div .ps-text>#{T.toStrict (snText sp)}
                <div .ps-grid>
                  <div .ps-section>
                    <div .ps-title>
                      <span .ps-badge .ps-badge-pos>Query (pos)
                      <a .btn .btn-save href=@{ProofQueryBinR}?kind=pos download>保存
                    <div .ps-body>
                      <pre id="psq-pos">loading...
                  <div .ps-section>
                    <div .ps-title>
                      <span .ps-badge .ps-badge-neg>Query (neg)
                      <a .btn .btn-save href=@{ProofQueryBinR}?kind=neg download>保存
                    <div .ps-body>
                      <pre id="psq-neg">loading...
                  <div .ps-section>
                    <div .ps-title>
                      <span .ps-badge .ps-badge-pos>Results (pos)
                      <span #ps-pos-status .ps-status>Searching...
                    <div .ps-body>
                      <div class="tab-tcds-content">
                        <div id="ps-pos-list" class="tc-holder">
                          <div class="span-preview-loading">loading...</div>
                  <div .ps-section>
                    <div .ps-title>
                      <span .ps-badge .ps-badge-neg>Results (neg)
                      <span #ps-neg-status .ps-status>Searching...
                    <div .ps-body>
                      <div class="tab-tcds-content">
                        <div id="ps-neg-list" class="tc-holder">
                          <div class="span-preview-loading">loading...</div>
            |]
            myDesign
            myFunction
        else defaultLayout [whamlet|<div class="error-message">Select final diagram first|]
    _ -> defaultLayout [whamlet|<div class="error-message">Not ready|]
  where
    (!!?) :: [a] -> Int -> Maybe a
    (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)

getProofProgressR :: Handler Value
getProofProgressR = do
  qpos <- liftIO $ readIORef currentPSQPosRef
  qneg <- liftIO $ readIORef currentPSQNegRef
  pos <- liftIO $ readIORef currentPSPosRef
  neg <- liftIO $ readIORef currentPSNegRef
  dpos <- liftIO $ readIORef currentPSDonePosRef
  dneg <- liftIO $ readIORef currentPSDoneNegRef
  return $ object
    [ "hasPos" .= (maybe False (const True) qpos)
    , "hasNeg" .= (maybe False (const True) qneg)
    , "posCount" .= length pos
    , "negCount" .= length neg
    , "posDone" .= dpos
    , "negDone" .= dneg
    ]

-- Proof precompute cache progress (for /inference mini indicator)
getProofCacheProgressR :: Handler Value
getProofCacheProgressR = do
  m <- liftIO $ readIORef proofCacheRef
  let entries = M.elems m
      posFound = sum (map (length . cachePos) entries)
      negFound = sum (map (length . cacheNeg) entries)
      posDoneN = length (filter cachePosDone entries)
      negDoneN = length (filter cacheNegDone entries)
      totalKeys = M.size m
  return $ object
    [ "keys" .= totalKeys
    , "pos" .= posFound
    , "neg" .= negFound
    , "posDone" .= posDoneN
    , "negDone" .= negDoneN
    ]

-- For a sentence: return per node/diag the POS/NEG/running flags if any cached PSQ includes that diagram's term
getProofCacheMarksR :: Handler Value
getProofCacheMarksR = do
  mDisc <- liftIO $ readIORef currentDiscourseNodesRef
  mSent <- lookupGetParam "sent"
  let parseInt :: TS.Text -> Maybe Int
      parseInt = readMaybe . TS.unpack
      sIdx = maybe 1 id (mSent >>= parseInt)
      s0 = sIdx - 1
      (!!?) :: [a] -> Int -> Maybe a
      (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)
  case mDisc >>= (!!? s0) of
    Nothing -> return $ object ["items" .= ([] :: [Value])]
    Just sp -> do
      st <- liftIO $ readIORef currentTCStateRef
      let nodeCount = length (snNodes sp)
          nodeIdxs = [1..nodeCount] :: [Int]
          pick k = M.lookup (sIdx, k) st
      let mkItem nidx didx hasP hasN runP runN =
            object [ "sidx" .= sIdx
                   , "nidx" .= nidx
                   , "didx" .= didx
                   , "pos"  .= hasP
                   , "neg"  .= hasN
                   , "runPos" .= runP
                   , "runNeg" .= runN
                   ]
      cache <- liftIO $ readIORef proofCacheRef
      let entries = M.elems cache
          -- helper: check diagram term hash against cache entry contexts (including extra/head terms)
          check termHash ce =
            let hit = any (== termHash) (cacheCtxHashes ce) || any (== termHash) (cacheExtraHashes ce)
            in if not hit then (False, False, False, False)
               else
                 let hasP = not (null (cachePos ce))
                     hasN = not (null (cacheNeg ce))
                     runP = not (cachePosDone ce) && null (cachePos ce)
                     runN = not (cacheNegDone ce) && null (cacheNeg ce)
                 in (hasP, hasN, runP, runN)
      let items =
            concatMap (\nidx ->
              case pick nidx of
                Just (TCDone diags) ->
                  let indexed = zip ([1..] :: [Int]) diags
                  in map (\(didx, d) ->
                           let term = DTT.trm (Tree.node d)
                               thash = Store.encode term
                               results = map (check thash) entries
                               anyP = or [p | (p,_,_,_) <- results]
                               anyN = or [n | (_,n,_,_) <- results]
                               anyRunP = or [rp | (_,_,rp,_) <- results]
                               anyRunN = or [rn | (_,_,_,rn) <- results]
                           in mkItem nidx didx anyP anyN anyRunP anyRunN
                         ) indexed
                _ -> []
            ) nodeIdxs
      return $ object ["items" .= items]

getProofListR :: Handler Html
getProofListR = do
  mk <- lookupGetParam "kind"
  dsp <- liftIO $ readIORef currentDisplaySettingRef
  case mk of
    Just "pos" -> do
      pos <- liftIO $ readIORef currentPSPosRef
      let indexed = zip ([1..] :: [Int]) pos
      defaultLayout $ do
        [whamlet|
          <div class="tab-tcds-content">
            $forall (idx, d) <- indexed
              <div .tab-tcds-inner data-diag-idx=#{idx}>^{WE.widgetizeWith dsp d}
        |]
    Just "neg" -> do
      neg <- liftIO $ readIORef currentPSNegRef
      let indexed = zip ([1..] :: [Int]) neg
      defaultLayout $ do
        [whamlet|
          <div class="tab-tcds-content">
            $forall (idx, d) <- indexed
              <div .tab-tcds-inner data-diag-idx=#{idx}>^{WE.widgetizeWith dsp d}
        |]
    _ -> defaultLayout [whamlet|<div class="error-message">invalid kind|]

getProofQueryR :: Handler Html
getProofQueryR = do
  mk <- lookupGetParam "kind"
  q <- case mk of
         Just "pos" -> liftIO $ readIORef currentPSQPosRef
         Just "neg" -> liftIO $ readIORef currentPSQNegRef
         _          -> return Nothing
  dsp <- liftIO $ readIORef currentDisplaySettingRef
  case q of
    Nothing -> defaultLayout [whamlet|<pre>loading...</pre>|]
    Just psq -> do
      -- Convert deBruijn to with-name for display
      let psqWN@(DWN.ProofSearchQuery sigWN _ _) = DWN.fromDeBruijnProofSearchQuery psq
          kindT = maybe "pos" id mk
      defaultLayout $ do
        [whamlet|
          <div class="tab-tcq-content-inference">^{WE.widgetizeWith dsp psqWN}
          <div .ps-sig>
            <button type="button" .btn id="ps-sig-btn-#{kindT}" onclick="toggleSignature('#{kindT}')">Show Signature
            <div .ps-sig-body id="ps-sig-body-#{kindT}" style="display: none">
              $if null sigWN
                <span .ps-sig-empty>(empty)
              $else
                <div class="tab-tcq-content-inference">^{WE.widgetizeWith dsp sigWN}
        |]

-- Start proving (pos/neg) lazily after /proofsearch renders
getProofStartR :: Handler Value
getProofStartR = do
  mk <- lookupGetParam "kind"
  nProof <- liftIO $ readIORef currentNProofRef
  -- the entailment search: give the prover the scope for inference
  scope <- liftIO $ readIORef currentProofScopeRef
  mProver <- liftIO $ fmap ($ scope) <$> readIORef currentProverRef
  case (mk, mProver) of
    (Just "pos", Just prover) -> do
      mpsq <- liftIO $ readIORef currentPSQPosRef
      case mpsq of
        Nothing -> return $ object ["status" .= ("no_psq" :: TS.Text)]
        Just psq -> do
          let key = Store.encode psq
          cache <- liftIO $ readIORef proofCacheRef
          let already = maybe False cachePosDone (M.lookup key cache) || maybe False (not . null . cachePos) (M.lookup key cache)
          if already
            then return $ object ["status" .= ("cached" :: TS.Text)]
            else do
              _ <- liftIO $ scheduleLimited $ do
                let l = NLI.takeNbest nProof (prover psq)
                m <- LT.uncons l
                case m of
                  Nothing -> atomicModifyIORef' proofCacheRef (\m0 ->
                              let ce = M.findWithDefault emptyCacheEntry key m0
                                  ce' = ce { cachePosDone = True }
                              in (M.insert key ce' m0, ()))
                  Just (d, _) -> do
                    atomicModifyIORef' proofCacheRef (\m0 ->
                      let ce = M.findWithDefault emptyCacheEntry key m0
                          ce' = ce { cachePos = cachePos ce ++ [d], cachePosDone = True }
                      in (M.insert key ce' m0, ()))
                    atomicModifyIORef' currentPSPosRef (\xs -> (xs ++ [d], ()))
                    atomicWriteIORef currentPSDonePosRef True
              return $ object ["status" .= ("started" :: TS.Text)]
    (Just "neg", Just prover) -> do
      mpsq <- liftIO $ readIORef currentPSQNegRef
      case mpsq of
        Nothing -> return $ object ["status" .= ("no_psq" :: TS.Text)]
        Just psq -> do
          let key = Store.encode psq
          cache <- liftIO $ readIORef proofCacheRef
          let already = maybe False cacheNegDone (M.lookup key cache) || maybe False (not . null . cacheNeg) (M.lookup key cache)
          if already
            then return $ object ["status" .= ("cached" :: TS.Text)]
            else do
              _ <- liftIO $ scheduleLimited $ do
                let l = NLI.takeNbest nProof (prover psq)
                m <- LT.uncons l
                case m of
                  Nothing -> atomicModifyIORef' proofCacheRef (\m0 ->
                              let ce = M.findWithDefault emptyCacheEntry key m0
                                  ce' = ce { cacheNegDone = True }
                              in (M.insert key ce' m0, ()))
                  Just (d, _) -> do
                    atomicModifyIORef' proofCacheRef (\m0 ->
                      let ce = M.findWithDefault emptyCacheEntry key m0
                          ce' = ce { cacheNeg = cacheNeg ce ++ [d], cacheNegDone = True }
                      in (M.insert key ce' m0, ()))
                    atomicModifyIORef' currentPSNegRef (\xs -> (xs ++ [d], ()))
                    atomicWriteIORef currentPSDoneNegRef True
              return $ object ["status" .= ("started" :: TS.Text)]
    _ -> return $ object ["status" .= ("no_prover" :: TS.Text)]
-- Export proof search query as binary file
getProofQueryBinR :: Handler TypedContent
getProofQueryBinR = do
  mk <- lookupGetParam "kind"
  q <- case mk of
         Just "pos" -> liftIO $ readIORef currentPSQPosRef
         Just "neg" -> liftIO $ readIORef currentPSQNegRef
         _          -> return Nothing
  case q of
    Nothing -> do
      addHeader "Content-Type" "text/plain; charset=utf-8"
      return $ TypedContent typePlain (toContent ("not ready" :: TS.Text))
    Just psq -> do
      let bs = Store.encode psq
          fname = case mk of
                    Just "neg" -> "proofsearch-query-neg.bin"
                    _          -> "proofsearch-query-pos.bin"
      addHeader "Content-Type" "application/octet-stream"
      addHeader "Content-Disposition" (TS.concat ["attachment; filename=\"", fname, "\""])
      return $ TypedContent "application/octet-stream" (toContent bs)

-- Start a typecheck for a given sentence/node
getInfTypecheckStartR :: Handler Value
getInfTypecheckStartR = do
  mSent <- lookupGetParam "sent"
  mTab  <- lookupGetParam "tab"
  let parseInt :: TS.Text -> Maybe Int
      parseInt = readMaybe . TS.unpack
      sIdx = maybe 1 id (mSent >>= parseInt)
      nIdx = maybe 1 id (mTab  >>= parseInt)
      key = (sIdx, nIdx)
  -- Check and start if needed
  st <- liftIO $ readIORef currentTCStateRef
  sel <- liftIO $ readIORef currentTCSelectionRef
  -- 依存（前文の選択）が満たされているかを確認
  let depsOk = all (\i -> i <= 0 || M.member i sel) [sIdx - 1]
  if not depsOk
    then return $ object ["status" .= ("blocked" :: TS.Text), "reason" .= ("need_previous_selection" :: TS.Text)]
    else case M.lookup key st of
    Just TCInProgress -> return $ object ["status" .= ("in_progress" :: TS.Text)]
    Just (TCDone _)   -> return $ object ["status" .= ("done" :: TS.Text)]
    Just (TCFailed _) -> return $ object ["status" .= ("failed" :: TS.Text)]
    _ -> do
      -- mark in progress
      liftIO $ atomicModifyIORef' currentTCStateRef (\m -> (M.insert key TCInProgress m, ()))
      -- spawn background job
      _ <- liftIO $ forkIO $ do
        mDisc <- readIORef currentDiscourseNodesRef
        mProver <- readIORef currentProverRef
        baseSig <- readIORef currentBaseSignatureRef
        baseCtx <- readIORef currentBaseContextRef
        mps <- readIORef currentParseSettingRef
        selMap <- readIORef currentTCSelectionRef
        let (!!?) :: [a] -> Int -> Maybe a
            (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)
        case (mDisc, mProver, mps) of
          (Just disc, Just prover, Just ps) -> do
            let s0 = sIdx - 1
                n0 = nIdx - 1
            case disc !!? s0 of
              Nothing -> atomicModifyIORef' currentTCStateRef (\m -> (M.insert key (TCFailed "bad sentence") m, ()))
              Just sp -> case snNodes sp !!? n0 of
                Nothing   -> atomicModifyIORef' currentTCStateRef (\m -> (M.insert key (TCFailed "bad node") m, ()))
                Just node -> do
                  let prevSels = [ (i, s) | i <- [1..(sIdx-1)], Just s <- [M.lookup i selMap] ]
                      tcProver = prover typeCheckScope
                      -- 直前までに選択された構文木の signature を、NLI.typeCheckOneSentence と同じ順に足す
                      sigPrev = foldl (extendSignature ps tcProver) baseSig
                                  [ n | (i, s) <- prevSels, Just sp' <- [disc !!? (i-1)], Just n <- [snNodes sp' !!? (selNodeIdx s - 1)] ]
                      -- 直前までの選択からコンテキストを構築（NLI.sequentialTypeCheck と同じく、新しい文の項を先頭に置く）
                      ctxPrev = foldl (\acc (_, s) -> DTT.trm (Tree.node (selDiagram s)) : acc) baseCtx prevSels
                      (_, _, lts) = NLI.typeCheckOneSentence ps tcProver sigPrev ctxPrev node
                  diags <- LT.toList lts
                  atomicModifyIORef' currentTCStateRef (\m -> (M.insert key (TCDone diags) m, ()))
          _ -> atomicModifyIORef' currentTCStateRef (\m -> (M.insert key (TCFailed "no prover") m, ()))
      return $ object ["status" .= ("started" :: TS.Text)]

-- Get result snippet for a given sentence/node
getInfTypecheckResultR :: Handler Html
getInfTypecheckResultR = do
  mSent <- lookupGetParam "sent"
  mTab  <- lookupGetParam "tab"
  let parseInt :: TS.Text -> Maybe Int
      parseInt = readMaybe . TS.unpack
      sIdx = maybe 1 id (mSent >>= parseInt)
      nIdx = maybe 1 id (mTab  >>= parseInt)
      key = (sIdx, nIdx)
  st <- liftIO $ readIORef currentTCStateRef
  dsp <- liftIO $ readIORef currentDisplaySettingRef
  selMap <- liftIO $ readIORef currentTCSelectionRef
  let selIdx :: Int
      selIdx = case M.lookup sIdx selMap of
                 Just s | selNodeIdx s == nIdx -> selDiagIdx s
                 _ -> 0
  case M.lookup key st of
    Just (TCDone diags) -> do
      let indexed = Prelude.zip ([1..] :: [Int]) diags
      defaultLayout $ do
        if Prelude.null diags
          then [whamlet|<p .error-message>⚠️ Type Check Failed... ⚠️|]
          else [whamlet|
            <div class="tab-tcds-content">
              $forall (idx, d) <- indexed
                <div .tab-tcds-inner :idx == selIdx:.tc-selected data-diag-idx=#{idx} onclick="selectTypecheck(#{sIdx},#{nIdx},#{idx})" title="select this diagram">
                  $if idx == selIdx
                    <div .badge-selected>Selected
                  ^{WE.widgetizeWith dsp d}
          |]
    Just (TCFailed msg) -> defaultLayout $ do
      [whamlet|<div .error-message>TypeCheck failed: #{msg}|]
    _ -> return [shamlet|<div data-tc-loading=1 .span-preview-loading>loading...|]

-- Select a diagram for a sentence (to unlock next sentence)
getInfTypecheckSelectR :: Handler Value
getInfTypecheckSelectR = do
  mSent <- lookupGetParam "sent"
  mTab  <- lookupGetParam "tab"
  mIdx  <- lookupGetParam "idx"
  let parseInt :: TS.Text -> Maybe Int
      parseInt = readMaybe . TS.unpack
      sIdx = maybe 1 id (mSent >>= parseInt)
      nIdx = maybe 1 id (mTab  >>= parseInt)
      dIdx = maybe 1 id (mIdx  >>= parseInt)
  st <- liftIO $ readIORef currentTCStateRef
  case M.lookup (sIdx, nIdx) st of
    Just (TCDone diags) ->
      let i = dIdx - 1
      in if i < 0 || i >= length diags
            then return $ object ["status" .= ("error" :: TS.Text), "reason" .= ("bad_index" :: TS.Text)]
            else do
              let chosen = diags !! i
              -- 1) 選択を保存（この文だけ上書き）
              liftIO $ atomicModifyIORef' currentTCSelectionRef (\m -> (M.insert sIdx (TCSelection nIdx dIdx chosen) m, ()))
              -- 2) 後続文の選択をクリア（整合性のため）
              liftIO $ atomicModifyIORef' currentTCSelectionRef (\m -> (M.filterWithKey (\k _ -> k <= sIdx) m, ()))
              -- 3) 後続文のTypeCheck状態をクリア（再計算させる）
              liftIO $ atomicModifyIORef' currentTCStateRef (\m -> (M.filterWithKey (\(k,_) _ -> k <= sIdx) m, ()))
              return $ object ["status" .= ("ok" :: TS.Text)]
    _ -> return $ object ["status" .= ("error" :: TS.Text), "reason" .= ("no_diagrams" :: TS.Text)]
    
-- HTML snippet: render a single node like Leaf Node layout
getNodeR :: Handler Html
getNodeR = do
  mpr <- liftIO $ readIORef currentParseResultRef
  case mpr of
    Nothing -> return [shamlet|<div class="error-message">ParseResult is not set|]
    Just pr -> do
      let text_sen = case pr of
                        NLI.SentenceAndParseTrees sentence _ -> sentence
                        _ -> T.empty
      mStart <- lookupGetParam "start"
      mEnd <- lookupGetParam "end"
      mSurface <- lookupGetParam "surface"
      mBeam <- lookupGetParam "beam"
      mIndex <- lookupGetParam "index"
      let parseInt :: TS.Text -> Maybe Int
          parseInt = readMaybe . TS.unpack
      mps <- liftIO $ readIORef currentParseSettingRef
      let beam :: Int
          beam = case mBeam >>= parseInt of
                   Just b -> b
                   Nothing -> maybe 32 CP.beamWidth mps
          idx :: Int
          idx = case mIndex >>= parseInt of
                  Just i -> i
                  Nothing -> 0
      chart <- liftIO $ case (mStart >>= parseInt, mEnd >>= parseInt, mSurface) of
                          (Just _, Just _, _) -> L.parse mps beam text_sen
                          (_, _, Just surf)   -> L.parse mps beam (T.fromStrict surf)
                          _                   -> L.parse mps beam text_sen
      let entries = M.toList chart
          normalize :: TS.Text -> TS.Text
          normalize = TS.filter (\c -> not (c `elem` delims))
          delims :: [Char]
          delims = [' ', '　', '。', '、', '，', '．', ',', '.', '!', '！', '?', '？']
      jpOptions <- liftIO $ maybe PL.defaultJpOptions (return . CP.langOptions) mps
      let tokens = map T.singleton $ T.unpack $ JP.purifyText jpOptions text_sen -- no morphological analysis is needed for the tokens
      let tokensN = map (normalize . T.toStrict) tokens
          nTok = length tokensN
          matchSpan :: TS.Text -> Maybe (Int,Int)
          matchSpan target
            | TS.null target = Nothing
            | otherwise =
                let go s e = if s >= nTok then Nothing
                              else if e > nTok then go (s+1) (s+2)
                              else let catse = TS.concat (take (e-s) (drop s tokensN)) in
                                   if catse == target then Just (s,e) else go s (e+1)
                in go 0 1
          pickByIndex :: Int -> Int -> [((Int,Int), [a])] -> Maybe ((Int,Int), [a])
          pickByIndex i j = find (\((i',j'),_) -> i'==i && j'==j)
      chosen <- case (mStart >>= parseInt, mEnd >>= parseInt, mSurface) of
                  (Just i, Just j, _) -> return $ pickByIndex i j entries
                  (_, _, Just surf) ->
                    case matchSpan (normalize surf) of
                      Just (i,j) -> return $ pickByIndex i j entries
                      Nothing    -> return Nothing
                  _ -> return Nothing
      nodeM <- case chosen of
                 Just (_, ns) -> return $ if null ns then Nothing else (ns !!? idx)
                 Nothing -> do
                   case mSurface of
                     Nothing -> return Nothing
                     Just surf -> do
                       subChart <- liftIO $ L.parse mps beam (T.fromStrict surf)
                       let prSub = Partial.extractParseResult beam subChart
                       case prSub of
                         Partial.Failed   -> return Nothing
                         Partial.Full ns  -> return $ ns !!? idx
                         Partial.Partial ns -> return $ ns !!? idx
      dsp <- liftIO $ readIORef currentDisplaySettingRef
      let dspCollapsed = dsp { WE.defaultExpandDepth = 0 }
      case nodeM of
        Nothing -> defaultLayout $ do
          [whamlet|<div class="error-message">No node|]
        Just node -> defaultLayout $ do
          WE.widgetizeWith dspCollapsed node
  where
    (!!?) :: [a] -> Int -> Maybe a
    (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)

-- Text export: UDTT preterm (semantics) as plain text for a selected tab's node
getExportSemTextR :: Handler TypedContent
getExportSemTextR = do
  mpr <- liftIO $ readIORef currentParseResultRef
  case mpr of
    Nothing -> sendResponse (TypedContent "text/plain" (toContent ("ParseResult is not set" :: TS.Text)))
    Just _ -> do
      nodes <- liftIO $ map ptNode . either (const []) id <$> waitParsedTrees
      mTab <- lookupGetParam "tab"
      let parseInt :: TS.Text -> Maybe Int
          parseInt = readMaybe . TS.unpack
          tab = maybe 1 id (mTab >>= parseInt)
          idx = tab - 1
      case nodes !!? idx of
        Nothing -> sendResponse (TypedContent "text/plain" (toContent ("Invalid tab index" :: TS.Text)))
        Just node -> do
          let semTerm = CCG.sem node
              txt = T.toStrict (toText semTerm)
          addHeader "Content-Type" "text/plain; charset=utf-8"
          sendResponse (TypedContent "text/plain" (toContent txt))
  where
    (!!?) :: [a] -> Int -> Maybe a
    (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)

-- Binary export: a proof search query launched for anaphora resolution
getAnaphoraQueryBinR :: Handler TypedContent
getAnaphoraQueryBinR = do
  mpr <- liftIO $ readIORef currentParseResultRef
  mTab <- lookupGetParam "tab"
  mIdx <- lookupGetParam "idx"
  let parseInt :: TS.Text -> Maybe Int
      parseInt = readMaybe . TS.unpack
      tab = maybe 1 id (mTab >>= parseInt)
      idx = maybe 1 id (mIdx >>= parseInt)
  case mpr of
    Nothing -> plainText "ParseResult is not set"
    Just _ -> do
      -- The parse trees (with the recorded queries) are computed once by showExpress
      trees <- liftIO $ either (const []) id <$> waitParsedTrees
      case (trees !!? (tab - 1)) >>= (\tree -> ptQueries tree !!? (idx - 1)) of
        Nothing -> plainText "Invalid tab/idx"
        Just psq -> do
          let bs :: BS.ByteString
              bs = Store.encode psq
              fname = TS.pack $ "anaphora-query-tab" ++ show tab ++ "-" ++ show idx ++ ".bin"
          addHeader "Content-Type" "application/octet-stream"
          addHeader "Content-Disposition" (TS.concat ["attachment; filename=\"", fname, "\""])
          return $ TypedContent "application/octet-stream" (toContent bs)
  where
    plainText :: TS.Text -> Handler TypedContent
    plainText msg = do
      addHeader "Content-Type" "text/plain; charset=utf-8"
      return $ TypedContent typePlain (toContent msg)
    (!!?) :: [a] -> Int -> Maybe a
    (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)

-- Binary export: UDTT preterm (semantics) of a selected tab's node
getExportSemR :: Handler TypedContent
getExportSemR = do
  mpr <- liftIO $ readIORef currentParseResultRef
  case mpr of
    Nothing -> sendResponse (TypedContent "text/plain" (toContent ("ParseResult is not set" :: TS.Text)))
    Just _ -> do
      nodes <- liftIO $ map ptNode . either (const []) id <$> waitParsedTrees
      mTab <- lookupGetParam "tab"
      let parseInt :: TS.Text -> Maybe Int
          parseInt = readMaybe . TS.unpack
          tab = maybe 1 id (mTab >>= parseInt)
          idx = tab - 1
      case nodes !!? idx of
        Nothing -> sendResponse (TypedContent "text/plain" (toContent ("Invalid tab index" :: TS.Text)))
        Just node -> do
          let semTerm = CCG.sem node
              bs :: BS.ByteString
              bs = Store.encode semTerm
              fname = TS.pack $ "sem_tab" ++ show tab ++ ".udtt"
          addHeader "Content-Type" "application/octet-stream"
          addHeader "Content-Disposition" (TS.concat ["attachment; filename=\"", fname, "\""])
          sendResponse (TypedContent "application/octet-stream" (toContent bs))
  where
    (!!?) :: [a] -> Int -> Maybe a
    (!!?) xs n = if n < 0 || n >= length xs then Nothing else Just (xs !! n)

-- Binary export: CCG node (syntax tree) of a selected tab (placeholder)
getExportNodeR :: Handler TypedContent
getExportNodeR = do
  addHeader "Content-Type" "text/plain"
  sendResponse (TypedContent "text/plain" (toContent ("Not implemented yet" :: TS.Text)))