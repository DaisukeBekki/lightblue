{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module DTS.Prover.Oracle.Oracle
    ( oracle
    , oracleBuilder
    , oovOracleBuilder
    ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import qualified DTS.DTTdeBruijn as DdB
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Text.Lazy as T
import qualified Data.Text.Lazy.IO as TIO
import qualified Data.Text.Lazy.Read as TR
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (BufferMode(LineBuffering), Handle, hFlush, hSetBuffering, hSetEncoding, utf8)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (CreateProcess(..), ProcessHandle, StdStream(CreatePipe, Inherit), createProcess, proc)
import Text.Read (readMaybe)
import DTS.Prover.Oracle.OracleUtils (loadWordEmbeddings, calcPScore)

defaultOovThreshold :: Float
defaultOovThreshold = 0.45

-- | Calibrate probability score s relative to threshold th so that (calibrateScore th s > 0.5) <=> (s > th).
calibrateScore :: Float -> Float -> Float
calibrateScore th s
    | abs (th - 0.5) < 1e-6 = s
    | s <= 0.0              = 0.0
    | s >= 1.0              = 1.0
    | otherwise             =
        let num = s * (1.0 - th)
            den = num + (1.0 - s) * th
        in if den <= 0.0 then 0.0 else num / den

resolveEmbeddingPath :: Maybe FilePath -> IO FilePath
resolveEmbeddingPath (Just path) = return path
resolveEmbeddingPath Nothing = do
    mLightblue <- lookupEnv "LIGHTBLUE"
    case mLightblue of
        Just lb | not (null lb) -> return (lb </> "data" </> "Embedding.csv")
        _ -> die $ unlines
            [ "LIGHTBLUE environment variable is not set."
            , "Set LIGHTBLUE to the lightblue directory or specify --oracleEmbedding <filepath>."
            , "To download Embedding.csv, run scripts/fetch-oracle-embedding.sh or visit:"
            , "https://github.com/DaisukeBekki/lightblue/releases/tag/oracle-embedding-v1"
            ]

ensureFileExists :: String -> FilePath -> [String] -> IO ()
ensureFileExists label path hints = do
    exists <- doesFileExist path
    unless exists $ die $ unlines $
        (label ++ " file not found: " ++ path) : hints

resolveWorkerScript :: IO FilePath
resolveWorkerScript = do
    mExplicit <- lookupEnv "LIGHTBLUE_OOV_WORKER"
    case mExplicit of
        Just p | not (null p) -> return p
        _ -> do
            mLightblue <- lookupEnv "LIGHTBLUE"
            case mLightblue of
                Just lb | not (null lb) -> return (lb </> "scripts" </> "jp_hec_oov_worker.py")
                _ -> die $ unlines
                    [ "LIGHTBLUE environment variable is not set."
                    , "Set LIGHTBLUE to the lightblue directory or set LIGHTBLUE_OOV_WORKER."
                    ]

-- | Resolve Python executable for the dynamic OOV worker:
--   1. LIGHTBLUE_OOV_PYTHON environment variable (if set)
--   2. $LIGHTBLUE/.venv-oov/bin/python (if created by scripts/setup-oov-oracle.sh)
--   3. "python3" on PATH
resolvePythonBin :: IO FilePath
resolvePythonBin = do
    mExplicit <- lookupEnv "LIGHTBLUE_OOV_PYTHON"
    case mExplicit of
        Just p | not (null p) -> return p
        _ -> do
            mLightblue <- lookupEnv "LIGHTBLUE"
            case mLightblue of
                Just lb | not (null lb) -> do
                    let venvPy = lb </> ".venv-oov" </> "bin" </> "python"
                    exists <- doesFileExist venvPy
                    return $ if exists then venvPy else "python3"
                _ -> return "python3"

resolveOovThreshold :: IO Float
resolveOovThreshold = do
    mVal <- lookupEnv "LIGHTBLUE_OOV_THRESHOLD"
    case mVal >>= readMaybe of
        Just th | th > 0.0 && th < 1.0 -> return th
        _ -> return defaultOovThreshold

loadOptionalOovCache :: IO (M.Map T.Text [[Float]])
loadOptionalOovCache = do
    mExplicit <- lookupEnv "LIGHTBLUE_OOV_EMBEDDING"
    case mExplicit of
        Just p | not (null p) -> do
            ensureFileExists "Oracle OOV embedding" p []
            loadWordEmbeddings p
        _ -> do
            mLightblue <- lookupEnv "LIGHTBLUE"
            case mLightblue of
                Just lb | not (null lb) -> do
                    let path = lb </> "data" </> "Embedding_OOV_HEC.csv"
                    exists <- doesFileExist path
                    if exists then loadWordEmbeddings path else return M.empty
                _ -> return M.empty

type WorkerProc = (Handle, Handle, ProcessHandle)

spawnOovWorker :: FilePath -> IO WorkerProc
spawnOovWorker workerScript = do
    pyBin <- resolvePythonBin
    let cp = (proc pyBin [workerScript])
            { std_in  = CreatePipe
            , std_out = CreatePipe
            , std_err = Inherit
            }
    (mIn, mOut, _, ph) <- createProcess cp
    case (mIn, mOut) of
        (Just hIn, Just hOut) -> do
            hSetEncoding hIn utf8
            hSetEncoding hOut utf8
            hSetBuffering hIn LineBuffering
            hSetBuffering hOut LineBuffering
            return (hIn, hOut, ph)
        _ -> die "Failed to open pipes for dynamic OOV worker process."

parseWorkerResponse :: T.Text -> Maybe [Float]
parseWorkerResponse rawLine =
    let stripped = T.strip rawLine
    in case T.stripPrefix "OK " stripped of
        Just payload ->
            let parseFloat t = case TR.double (T.strip t) of
                    Right (d, _) -> Just (realToFrac d :: Float)
                    _            -> Nothing
                dims = mapMaybe parseFloat (T.splitOn "," payload)
            in if length dims == 10 then Just dims else Nothing
        Nothing -> Nothing

queryDynamicWorker :: FilePath -> MVar (Maybe WorkerProc) -> T.Text -> IO (Maybe [Float])
queryDynamicWorker workerScript workerRef word =
    modifyMVar workerRef $ \mProc -> do
        res <- try $ do
            procTuple@(hIn, hOut, _) <- case mProc of
                Just existing -> return existing
                Nothing       -> spawnOovWorker workerScript
            let cleanWord = T.replace "\n" " " (T.replace "\r" " " word)
            TIO.hPutStrLn hIn cleanWord
            hFlush hIn
            resp <- TIO.hGetLine hOut
            return (procTuple, parseWorkerResponse resp)
        case res of
            Right (procTuple, mVec) -> return (Just procTuple, mVec)
            Left (_ :: SomeException) -> return (Nothing, Nothing)

lookupWordDynamic :: M.Map T.Text [[Float]]
                  -> MVar (M.Map T.Text [[Float]])
                  -> FilePath
                  -> MVar (Maybe WorkerProc)
                  -> T.Text
                  -> IO (Maybe [[Float]])
lookupWordDynamic baseMap cacheRef workerScript workerRef key
    | T.null key = return Nothing
    | Just embs <- M.lookup key baseMap = return (Just embs)
    | otherwise = do
        cached <- M.lookup key <$> readMVar cacheRef
        case cached of
            Just []   -> return Nothing
            Just embs -> return (Just embs)
            Nothing   -> do
                mVec <- queryDynamicWorker workerScript workerRef key
                let entry = maybe [] (:[]) mVec
                modifyMVar cacheRef $ \m -> return (M.insert key entry m, ())
                return (if null entry then Nothing else Just entry)

scorePairLists :: ([Float] -> [Float] -> Float) -> [[Float]] -> [[Float]] -> Maybe Float
scorePairLists scorer pEmbs cEmbs =
    let allScores = [ scorer pEmb cEmb | pEmb <- pEmbs, cEmb <- cEmbs ]
    in if null allScores then Nothing else Just (maximum allScores)

oracle :: (DdB.ConName, DdB.ConName) -> IO Float
oracle (childName, parentName) = do
    oracleFun <- oracleBuilder Nothing
    return $ oracleFun childName parentName

oracleBuilder :: Maybe FilePath -> IO (DdB.ConName -> DdB.ConName -> Float)
oracleBuilder mEmbPath = do
    embPath <- resolveEmbeddingPath mEmbPath
    ensureFileExists "Oracle embedding" embPath
        [ "Run scripts/fetch-oracle-embedding.sh or download it from:"
        , "https://github.com/DaisukeBekki/lightblue/releases/tag/oracle-embedding-v1"
        ]
    let alpha = 0.1
    embMap <- loadWordEmbeddings embPath
    return $ \childName parentName ->
        let stripTilde = T.filter (/= '~')
            pResult = M.lookup (stripTilde parentName) embMap
            cResult = M.lookup (stripTilde childName)  embMap
        in case (pResult, cResult) of
            (Just pEmbs, Just cEmbs) ->
                maybe 0.0 id (scorePairLists (calcPScore alpha) pEmbs cEmbs)
            _ -> 0.0

-- | Build an OOV-capable lexical oracle that uses Embedding.csv for known words
-- and lazily invokes the Japanese BERT + JP-HEC worker for out-of-vocabulary words.
oovOracleBuilder :: Maybe FilePath -> IO (DdB.ConName -> DdB.ConName -> Float)
oovOracleBuilder mEmbPath = do
    embPath <- resolveEmbeddingPath mEmbPath
    ensureFileExists "Oracle embedding" embPath
        [ "Run scripts/fetch-oracle-embedding.sh or download it from:"
        , "https://github.com/DaisukeBekki/lightblue/releases/tag/oracle-embedding-v1"
        ]
    workerScript <- resolveWorkerScript
    ensureFileExists "Oracle OOV worker" workerScript
        [ "Run scripts/setup-oov-oracle.sh to install dependencies and download OOV models." ]
    baseMap    <- loadWordEmbeddings embPath
    initOovMap <- loadOptionalOovCache
    oovTh      <- resolveOovThreshold
    cacheRef   <- newMVar initOovMap
    workerRef  <- newMVar Nothing
    let alpha = 0.1
        stripTilde = T.strip . T.filter (/= '~')
    return $ \childName parentName ->
        let cKey = stripTilde childName
            pKey = stripTilde parentName
        in case (M.lookup pKey baseMap, M.lookup cKey baseMap) of
            (Just pEmbs, Just cEmbs) ->
                maybe 0.0 id (scorePairLists (calcPScore alpha) pEmbs cEmbs)
            _ ->
                if T.null cKey || T.null pKey || cKey == pKey
                    then 0.0
                    else unsafePerformIO $ do
                        mCEmbs <- lookupWordDynamic baseMap cacheRef workerScript workerRef cKey
                        mPEmbs <- lookupWordDynamic baseMap cacheRef workerScript workerRef pKey
                        case (mPEmbs, mCEmbs) of
                            (Just pEmbs, Just cEmbs) ->
                                return $ maybe 0.0 (calibrateScore oovTh) (scorePairLists (calcPScore alpha) pEmbs cEmbs)
                            _ -> return 0.0
