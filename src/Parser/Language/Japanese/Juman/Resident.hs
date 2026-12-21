{-# OPTIONS -Wall #-}
{-# LANGUAGE OverloadedStrings #-}

{-|
Module      : Parser.Language.Japanese.Juman.Resident
Copyright   : (c) Daisuke Bekki, 2026
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta
AI-policy   : AI-generated

Japanese morphological analyzers (JUMAN, JUMAN++, KWJA) kept running across sentences.

Starting an analyzer costs far more than analyzing a sentence: JUMAN++ takes about 1.8 seconds
to start and 0.1 seconds per sentence, and KWJA takes about 10 seconds to load its models
and 2.5 seconds per sentence (measured on 2026-12-09).
This module starts an analyzer once, sends it one sentence at a time through its stdin,
and reads its output from its stdout.

* JUMAN and JUMAN++ read one sentence per line and end each output with the line @EOS@.
* KWJA without @--text@ runs interactively: it loads its models once, reads lines up to the line @EOD@,
  and ends each output with the line @EOD@. Its output is the same as that of @kwja --text@
  except for the comment lines beginning with @#@.
-}
module Parser.Language.Japanese.Juman.Resident (
  MorphAnalyzerName(..)
  , Analyzer
  , analyzerName
  , startAnalyzer
  , stopAnalyzer
  , withAnalyzer
  , analyzeLines
  , analyze
  , buildAnalyzer
  ) where

import Prelude as P
import Control.Concurrent.MVar (MVar, newMVar, withMVar, modifyMVar, modifyMVar_)   --base
import Control.Exception (bracket, catch, IOException, throwIO)  --base
import Control.Concurrent (forkIO)                         --base
import Control.Monad (when, void)                          --base
import qualified Data.Char as C                            --base
import qualified System.Environment as E                   --base
import qualified System.IO as IO                           --base
import qualified System.IO.Error as IOE                    --base
import System.Timeout (timeout)                            --base
import qualified Data.Text.Lazy as T                       --text
import qualified Data.Text.Lazy.IO as T                    --text
import qualified System.Process as P                       --process
import qualified Parser.KWJA as KW                         --parserModules

-- | The morphological analyzers that lightblue can call.
data MorphAnalyzerName = JUMAN | JUMANPP | KWJA deriving (Eq,Show)

instance Read MorphAnalyzerName where
  readsPrec _ r =
    [(JUMAN,s) | (x,s) <- lex r, map C.toLower x == "juman"]
    ++ [(JUMANPP,s) | (x,s) <- lex r, map C.toLower x == "jumanpp"]
    ++ [(KWJA,s) | (x,s) <- lex r, map C.toLower x == "kwja"]

-- | A running analyzer.
data Analyzer = Analyzer {
  analyzerName :: MorphAnalyzerName  -- ^ which analyzer it is
  , process :: P.ProcessHandle
  , lock :: MVar (IO.Handle, IO.Handle)
    -- ^ its stdin and stdout.  The MVar lets one sentence at a time go through the process.
  }

-- | The command that starts an analyzer, and the line that ends its output for one sentence.
commandOf :: MorphAnalyzerName -> (FilePath, T.Text)
commandOf JUMAN   = ("juman",   "EOS")
commandOf JUMANPP = ("jumanpp", "EOS")
commandOf KWJA    = ("kwja",    "EOD")

-- | Starts an analyzer.
-- | Its stderr is read and discarded by a thread of its own, since KWJA writes its progress there.
-- | (Opening /dev/null for it instead goes wrong when lightblue has closed its own stdin after reading it:
-- | /dev/null then gets fd 0, which the child overwrites with its stdin pipe, so that KWJA's stderr
-- | ends up in its own stdin pipe and KWJA fails.)
-- | PYTHONUNBUFFERED is set because Python buffers its stdout when it is a pipe,
-- | in which case KWJA's output would not come back until the buffer is full.
startAnalyzer :: MorphAnalyzerName -> IO Analyzer
startAnalyzer name = do
  env <- E.getEnvironment
  let (cmd,_) = commandOf name
      env' = ("PYTHONUNBUFFERED","1") : filter ((/= "PYTHONUNBUFFERED") . fst) env
  (mIn, mOut, mErr, ph) <- P.createProcess (P.proc cmd []) {
    P.std_in  = P.CreatePipe
    , P.std_out = P.CreatePipe
    , P.std_err = P.CreatePipe
    , P.env = Just env'
    }
  case (mIn, mOut, mErr) of
    (Just hIn, Just hOut, Just hErr) -> do
      mapM_ (\h -> IO.hSetEncoding h IO.utf8 >> IO.hSetBuffering h IO.LineBuffering) [hIn, hOut]
      _ <- forkIO $ discard hErr
      l <- newMVar (hIn, hOut)
      return $ Analyzer name ph l
    _ -> ioError $ IOE.userError $ "Resident.startAnalyzer: failed to open pipes to " ++ cmd
  where
    -- | Reads a handle until its end and throws the contents away.
    discard h = do
      IO.hSetBinaryMode h True
      let loop = do
            eof <- IO.hIsEOF h
            if eof then IO.hClose h else IO.hGetLine h >> loop
      loop `catch` (\e -> const (return ()) (e :: IOException))

-- | Stops an analyzer.  Closing its stdin makes it exit by itself;
-- | if it does not exit within 5 seconds, it is terminated.
stopAnalyzer :: Analyzer -> IO ()
stopAnalyzer an = do
  withMVar (lock an) $ \(hIn, hOut) -> do
    IO.hClose hIn `catch` ignore
    IO.hClose hOut `catch` ignore
  exited <- timeout 5000000 $ P.waitForProcess (process an)
  case exited of
    Just _  -> return ()
    Nothing -> do
      P.terminateProcess (process an)
      void $ P.waitForProcess (process an)
  where ignore :: IOException -> IO ()
        ignore _ = return ()

-- | Runs an action with an analyzer, and stops the analyzer afterwards (also on an exception).
withAnalyzer :: MorphAnalyzerName -> (Analyzer -> IO a) -> IO a
withAnalyzer name = bracket (startAnalyzer name) stopAnalyzer

-- | Analyzes one sentence and returns the analyzer's output lines for it, ending with the line @EOS@.
-- | The lines are returned as they are: the comment lines (@#@ of KWJA, @\@@ of JUMAN),
-- | the bunsetsu lines (@*@) and the basic phrase lines (@+@) are not removed.
-- | Line breaks in the sentence are removed, since the analyzers read one sentence per line.
-- | An empty sentence is not sent, and yields only @EOS@.
analyzeLines :: Analyzer -> T.Text -> IO [T.Text]
analyzeLines an sentence
  | T.null sentence' = return ["EOS"]
  | otherwise = withMVar (lock an) $ \(hIn, hOut) -> do
      T.hPutStrLn hIn sentence'
      when (analyzerName an == KWJA) $ T.hPutStrLn hIn "EOD"
      IO.hFlush hIn
      ls <- readUntilEnd hOut [] `catch` died
      -- JUMAN and JUMAN++ end with EOS itself; KWJA ends each sentence with EOS before EOD.
      return $ if analyzerName an == KWJA then ls else ls ++ ["EOS"]
  where
    sentence' = T.filter (\c -> c /= '\n' && c /= '\r') sentence
    (_, end) = commandOf (analyzerName an)
    readUntilEnd h acc = do
      l <- T.hGetLine h
      if l == end
        then return $ reverse acc
        else readUntilEnd h (l:acc)
    died :: IOException -> IO a
    died e = throwIO $ IOE.userError $
      "Resident.analyzeLines: " ++ show (analyzerName an) ++ " stopped answering (" ++ show e ++ ")"

-- | Analyzes one sentence and returns the analyzer's output read as 'KW.KWJAData', one for each line.
-- | KWJA's comment lines (@# S-ID:...@) and bunsetsu lines (@* 1D ...@) are removed, as in 'KW.callKWJA';
-- | its basic phrase lines (@+ 1D ...@) become 'KW.KWJA', and the morpheme lines and @EOS@ become 'KW.Juman'.
-- | JUMAN's lines beginning with @\@@ become 'KW.Juman' of @AltWord@ (of nlp-tools' Text.Juman).
-- | A line that cannot be read becomes 'KW.Err'.
analyze :: Analyzer -> T.Text -> IO [KW.KWJAData]
analyze an sentence = do
  ls <- analyzeLines an sentence
  return $ map (KW.kwjaParser . T.toStrict) $ filter keep ls
  where
    keep l = not (T.null l) && not (analyzerName an == KWJA && (isComment l || isBunsetsu l))
    -- | A morpheme "#" or "*" also begins its line with "# " or "* ", so the second field tells them apart:
    -- | a comment line has "S-ID:..." there, and a bunsetsu line has its dependency such as "1D" or "-1D".
    secondField l = case T.words l of
                      (_:f:_) -> f
                      _ -> T.empty
    isComment l = "# " `T.isPrefixOf` l && "S-ID:" `T.isPrefixOf` secondField l
    isBunsetsu l = "* " `T.isPrefixOf` l && isDependency (secondField l)
    isDependency f = case T.unsnoc (T.dropWhile (== '-') f) of
                       Just (ds, t) -> not (T.null ds) && T.all C.isDigit ds && t `elem` ("DPAI" :: String)
                       Nothing -> False

-- | Returns a function that analyzes a sentence, and an action that stops the analyzer.
-- | The analyzer is started when the function is first called, and kept running until the action is run,
-- | so that a command that analyzes no sentence does not pay for starting it (about 10 seconds for KWJA).
-- | An empty sentence does not start it.  Calling the function after the action starts the analyzer again.
buildAnalyzer :: MorphAnalyzerName -> IO (T.Text -> IO [KW.KWJAData], IO ())
buildAnalyzer name = do
  ref <- newMVar Nothing
  let running = modifyMVar ref $ \m -> case m of
        Just an -> return (m, an)
        Nothing -> do
          an <- startAnalyzer name
          return (Just an, an)
      analyzeSentence sentence
        | T.all (\c -> c == '\n' || c == '\r') sentence = return [KW.kwjaParser "EOS"]
        | otherwise = running >>= \an -> analyze an sentence
      stop = modifyMVar_ ref $ \m -> mapM_ stopAnalyzer m >> return Nothing
  return (analyzeSentence, stop)
