{-# OPTIONS -Wall #-}
{-# LANGUAGE OverloadedStrings, RecordWildCards #-}

import Options.Applicative hiding (style) --optparse-applicative
import Control.Applicative (optional)     --base
import Control.Monad (forM, when)         --base
import Control.Concurrent (newQSem, waitQSem, signalQSem) --base
import Control.Concurrent.Async (async, wait) --async
import Control.Exception (bracket, bracket_) --base
import qualified System.Directory as D    --directory
import Data.Char (toLower)
import Data.Maybe (fromMaybe)               --base
import ListT (toList)                     --list-t
import qualified Data.Text.Lazy as T      --text
import qualified Data.Text.Lazy.IO as T   --text
import qualified Data.Text as StrictT     --text
import qualified Data.Text.IO as StrictT  --text
import Data.Ratio ((%))                   --base
import qualified Data.List as L           --base
import qualified Data.Fixed as F          --base
import qualified System.IO as S           --base
import qualified System.Environment as E -- base
import qualified Data.Map as M            --container
import qualified Data.Time as Time        --time
import qualified Parser.ChartParser as CP
import qualified Parser.PartialParsing as CP
import qualified Parser.Language.Japanese.Lexicon as JLEX
import qualified Parser.Language.Japanese.MyLexicon as JLEX
import qualified Parser.Language.Japanese.Juman.Resident as Resident
import qualified Parser.Language.Japanese.Filter as JFilter
import Parser.Language.Japanese.Filter.KNPFilter (knpFilter)    --lightblue
import Parser.Language.Japanese.Filter.KWJAFilter (kwjaFilter)  --lightblue
import qualified Parser.Language.English.Lexicon as ELEX
import Parser.Language (LangOptions(..))
import Parser.LangOptions (defaultJpOptions,defaultEnOptions)
import qualified Interface as I
import qualified Interface.Text as T
import qualified Interface.HTML as I
import qualified Interface.PrintParseResult as PPR
import qualified Interface.Express.Express as Express
import qualified JSeM as J
import qualified JSeM.XML as J
import qualified DTS.UDTTdeBruijn as UDTT
import qualified DTS.DTTdeBruijn as DTT
import qualified DTS.DTTwithName as DTTwN
import DTS.TypeChecker (typeCheck,typeInfer,nullProver)
import qualified DTS.QueryTypes as QT
import qualified DTS.NaturalLanguageInference as NLI
import qualified JSeM as JSeM                         --jsem
import qualified ML.Exp.Classification.Bounded as NLP --nlp-tools
import qualified DTS.Prover.Oracle.Oracle as Oracle

data Options = Options Lang Command I.Style NLI.ProverName FilePath Int Int Int Int QT.ProofScope Int Int Bool Bool Bool Bool (Maybe Int) Bool Bool Bool (Maybe Express.Browser) (Maybe Express.LexicalItemsPosition) Bool (Maybe FilePath) Bool

data Command =
  Parse I.ParseOutput
  | JSeM String Int Int
  | Numeration 
  | Demo
  | Version
  | Stat
  | Test
    deriving (Show, Eq)

data Lang = JP Resident.MorphAnalyzerName JFilter.FilterName | EN deriving (Show, Eq)

proofScopeReader :: ReadM QT.ProofScope
proofScopeReader = eitherReader $ \s -> case s of
  "all"   -> Right QT.AllProof
  "first" -> Right QT.FirstProofOnly
  _       -> Left "proofscope must be all or first"

lexicalPosReader :: ReadM Express.LexicalItemsPosition
lexicalPosReader = eitherReader $ \s ->
  case map toLower s of
    "top"    -> Right Express.LexTop
    "bottom" -> Right Express.LexBottom
    "none"   -> Right Express.LexNone
    _        -> Left "Expected one of: top|bottom|none"

expressBrowserReader :: ReadM Express.Browser
expressBrowserReader = eitherReader $ \s ->
  case map toLower s of
    "default" -> Right Express.BrowserDefault
    "chrome"  -> Right Express.BrowserChrome
    "firefox" -> Right Express.BrowserFirefox
    _         -> Left "Expected one of: default|chrome|firefox"

-- <$> :: (a -> b) -> Parser a -> Parser b
-- <*> :: Parser (a -> b) -> Parser a -> Parser b

jpParser :: Parser Lang
jpParser = JP
  <$> option auto
    ( long "ma"
      <> short 'm' 
      <> metavar "juman|jumanpp|kwja"
      <> value Resident.KWJA
      <> help "Specify morphological analyzer (default: KWJA)" )
  <*> option auto
    ( long "filter"
      <> metavar "knp|kwja|none"
      <> value JFilter.NONE
      <> help "Specify node filter (default: NONE)" )

enParser :: Parser Lang
enParser = pure EN

--commandReader :: String -> a -> String -> [(a,String)]
--commandReader r command option = [(command,s) | (x,s) <- lex r, map C.toLower x == option]

optionParser :: Parser Options
optionParser = 
  -- flag' Version ( long "version" 
  --               <> short 'v' 
  --               <> hidden
  --               <> help "Print the lightblue version" )
  -- <|> 
  -- flag' Stat ( long "stat"
  --            <> hidden 
  --            <> help "Print the lightblue statistics" )
  -- <|> 
  -- flag' Test ( long "test"
  --            <> hidden 
  --            <> internal
  --            <> help "Execute the test code" )
  -- <|> 
  Options
    <$> subparser
      (command "jp"
           (info jpParser
                 (progDesc "Local options: [-m juman|jumanpp|kwja] [--filter knp|kwja|none] (The default values: -m kwja --filter none" ))
      <> command "en"
           (info enParser
                 (progDesc "No local options" ))
      )
    <*> subparser 
      (command "parse"
           (info parseOptionParser
                 (progDesc "Local options: [-o|--output tree|postag] (The default values: -o tree)" ))
      <> command "jsem"
           (info jsemOptionParser
                 (progDesc "Local options: [--jsemid <string>] [--nsample <int>] [--jobs <int>] (The default values: --jsemid all --nsample -1 --jobs 1)" ))
      <> command "numeration"
           (info (pure Numeration)
                 (progDesc "Shows all the lexical items in each of the numeration for the inupt sentences." ))
      <> command "demo"
           (info (pure Demo)
                 (progDesc "Sequentially shows parsing results of a given corpus. No local options." ))
      <> command "version"
           (info (pure Version)
                 (progDesc "Print the lightblue version." ))
      <> command "stat"
           (info (pure Stat)
                 (progDesc "Print the lightblue statistics." ))
      <> command "test"
           (info (pure Test)
                 (progDesc "Execute the test code." ))
      -- <> command "debug"
      --      (info debugOptionParser
      --            (progDesc "shows all the parsing results between the two pivots. Local options: INT INT (No default values)" ))
      <> metavar "COMMAND (=parse|jsem|numeration|demo|version|stat)"
      <> commandGroup "Available COMMANDs and thier local options"
      <> help "specifies the task to execute.  See 'Available COMMANDs ...' below about local options for each command"
      )
    <*> option auto
      ( long "style"
      <> short 's'
      <> metavar "text|tex|xml|html|express"
      <> help "Print results in the specified format"
      <> showDefault
      <> value I.HTML )
    <*> option auto
      ( long "prover"
      <> short 'p'
      <> metavar "Wani|Null"
      <> showDefault
      <> value NLI.Wani
      <> help "Choose prover" )
    <*> strOption 
      ( long "file"
      <> short 'f'
      <> metavar "FILEPATH"
      <> help "Reads input texts from FILEPATH (Specify '-' to use stdin)"
      <> showDefault
      <> value "-" )
    <*> option auto 
      ( long "beam"
      <> short 'b'
      <> help "Specify the beam width"
      <> showDefault
      <> value 32
      <> metavar "INT" )
    <*> option auto 
      ( long "nparse"
      -- <> short 'n'
      <> help "Show N-best parse trees for each sentence"
      <> showDefault
      <> value 1
      <> metavar "INT" )
    <*> option auto 
      ( long "ntypecheck"
      -- <> short 'n'
      <> help "Show N-best type check diagram for each logical form"
      <> showDefault
      <> value 1
      <> metavar "INT" )
    <*> option auto 
      ( long "nproof"
      -- <> short 'n'
      <> help "Show N-best proof diagram for each proof search"
      <> showDefault
      <> value (-1)
      <> metavar "INT" )
    <*> option proofScopeReader
      ( long "proofscope"
      <> help "Search all proof or first proof only in inference"
      <> showDefaultWith (const "first")
      <> value QT.FirstProofOnly
      <> metavar "all|first" )
    <*> option auto 
      ( long "maxdepth"
      <> help "Set the maximum search depth in proof search"
      <> showDefault
      <> value 5
      <> metavar "INT" )
    <*> option auto 
      ( long "maxtime"
      <> help "Set the maximum search time in proof search (in milliseconds)"
      <> showDefault
      <> value 3000
      <> metavar "INT" )
    <*> switch 
      ( long "noTypeCheck"
      <> help "If True, execute no type checking for LFs" )
    <*> switch 
      ( long "noInference"
      <> help "If true, execute no inference" )
    <*> switch 
      ( long "time"
      <> help "Show the execution time in stderr" )
    <*> switch 
      ( long "verbose"
      <> help "Show logs of type inferer and type checker" )
    <*> optional (option auto
      ( long "depth"
      <> metavar "INT"
      <> help "Set the expand depth for Express view" ))
    <*> switch
      ( long "noShowCat"
      <> help "If True, hide categories in Express view" )
    <*> switch
      ( long "noShowSem"
      <> help "If True, hide semantics in Express view" )
    <*> switch
      ( long "leafVertical"
      <> help "If True, list lexical items vertically in Express view" )
    <*> optional (option expressBrowserReader
      ( long "browser"
      <> metavar "chrome|firefox|default"
      <> help "Choose browser for Express view (default: system default)" ))
    <*> optional (option lexicalPosReader
      ( long "lexicalPos"
      <> metavar "top|bottom|none"
      <> help "Set Lexical Items position in Express view" ))
    <*> switch 
      ( long "enableOracle"
      <> help "Enable Oracle if specified" )
    <*> optional (strOption
      ( long "oracleEmbedding"
      <> metavar "FILEPATH"
      <> help "Specify path to Oracle Embedding.csv (default: $LIGHTBLUE/data/Embedding.csv)" ))
    <*> switch
      ( long "enableNegativeOracle"
      <> help "Experimentally treat low oracle scores as negative evidence (requires --enableOracle)" )

parseOptionParser :: Parser Command
parseOptionParser = Parse
  <$> option auto
    ( long "output"
    <> short 'o'
    <> metavar "tree|postag"
    <> help "Specify the output content"
    <> showDefault
    <> value I.TREE )

jsemOptionParser :: Parser Command
jsemOptionParser = JSeM
  <$> strOption
    ( long "jsemid"
      <> metavar "STRING"
      <> showDefault
      <> value "all"
      <> help "Skip JSeM data the JSeM ID of which is not equial to this value")
  <*> option auto
    ( long "nsample"
      <> showDefault
      <> value (-1)
      <> metavar "INT"
      <> help "How many data to process")
  <*> option auto
    ( long "jobs"
      <> showDefault
      <> value 1
      <> metavar "INT"
      <> help "How many JSeM problems to process in parallel (the output is printed in the original order)")

-- debugOptionParser :: Parser Command
-- debugOptionParser = Debug
--   <$> argument auto idm
--   <*> argument auto idm

-- | Main function.  Check README.md for the usage.
main :: IO ()
main = customExecParser p opts >>= lightblueMain 
  where opts = info (helper <*> optionParser)
                 ( fullDesc
                 <> progDesc "Usage: lightblue LANG COMMAND <local options> <global options>"
                 <> header "lightblue - a CCG parser with DTS (c) Daisuke Bekki and Bekki Laboratory" )
        p = prefs showHelpOnEmpty

lightblueMain :: Options -> IO ()
lightblueMain (Options lang commands style proverName filepath beamW nParse nTypeCheck nProof proofScope maxDepth maxTime noTypeCheck noInference ifTime verbose mDepth noShowCat noShowSem leafVertical mExpressBrowser mLexPos enableOracle mOracleEmbedding enableNegativeOracle) = do
  start <- Time.getCurrentTime
  (langOptions, stopAnalyzer) <- case lang of
                   JP morphaName filterName -> do
                        jpo <- defaultJpOptions
                        -- the KWJA filter reads KWJA's analysis (its basic phrase lines)
                        let morphaName' = if filterName == JFilter.KWJA then Resident.KWJA else morphaName
                        when (morphaName' /= morphaName) $
                          S.hPutStrLn S.stderr "--filter kwja reads KWJA's analysis, so -m kwja is used."
                        (analyzer, stopAnalyzer) <- Resident.buildAnalyzer morphaName'
                        return (jpo {
                          morphaName = morphaName',
                          morphAnalyzer = analyzer,
                          nodeFilterBuilder = case filterName of
                                                JFilter.KNP  -> \_ -> knpFilter -- KNP runs its own analysis
                                                JFilter.KWJA -> kwjaFilter
                                                JFilter.NONE -> \_ _ -> return (\_ _ -> id) 
                          }, stopAnalyzer)
                   EN -> return (defaultEnOptions, return ())
  contents <- case filepath of
                "-" -> T.getContents
                _   -> T.readFile filepath
  let ifPurify = True
      ifDebug = Nothing
      parseSetting = CP.ParseSetting langOptions beamW nParse nTypeCheck proofScope nProof ifPurify ifDebug noInference verbose
  -- | Main routine
  lightblueMainLocal commands parseSetting contents
  -- | Stop the morphological analyzer (if it has been started)
  stopAnalyzer
  -- | Show execution time
  stop <- Time.getCurrentTime
  if ifTime
     then S.hPutStrLn S.stderr $ "Total Execution Time: " ++ (show $ Time.diffUTCTime stop start)
     else return ()
  where
    -- | The display setting for Express (the options --depth, --noShowCat, --noShowSem, --leafVertical, --lexicalPos)
    displaySetting = Express.defaultDisplaySetting {
        Express.defaultExpandDepth   = fromMaybe (Express.defaultExpandDepth Express.defaultDisplaySetting) mDepth
      , Express.showCat              = not noShowCat
      , Express.showSem              = not noShowSem
      , Express.leafVertical         = leafVertical
      , Express.lexicalItemsPosition = fromMaybe (Express.lexicalItemsPosition Express.defaultDisplaySetting) mLexPos
      }
    -- |
    -- | Parse command
    -- |
    lightblueMainLocal (Parse output) parseSetting contents = do
      maybeOracle <- if enableOracle
                then Just <$> Oracle.oracleBuilder mOracleEmbedding
                else return Nothing
      let handle = S.stdout
          prover = NLI.getProver proverName $ QT.defaultProofSearchSetting {
            QT.maxDepth = Just maxDepth,
            QT.maxTime = Just maxTime,
            QT.oracle = maybeOracle,
            QT.enableNegativeOracle = enableNegativeOracle
            }
          posTagOnly = case output of
                         I.TREE -> False
                         I.POSTAG -> True
      parseResult <- NLI.parseWithTypeCheck parseSetting prover [("dummy",DTT.Entity)] [] $ T.lines contents
      case style of
        I.EXPRESS -> do
          Express.setTypeCheckProver parseSetting prover
          Express.showExpress displaySetting mExpressBrowser parseSetting parseResult
        _ -> do
          S.hPutStrLn handle $ I.headerOf style
          _ <- PPR.printParseResult handle style 1 noTypeCheck posTagOnly "input" parseResult
          S.hPutStrLn handle $ I.footerOf style
    --
    -- | JSeM command
    -- 
    lightblueMainLocal (JSeM jsemID nSample jobs) parseSetting contents = do
      maybeOracle <- if enableOracle
                then Just <$> Oracle.oracleBuilder mOracleEmbedding
                else return Nothing
      parsedJSeM <- J.xml2jsemData $ T.toStrict contents
      let parsedJSeM'
            | jsemID == "all" = parsedJSeM
            | otherwise = dropWhile (\j -> (J.jsem_id j) /= (StrictT.pack jsemID)) parsedJSeM
          parsedJSeM''
            | nSample < 0 = parsedJSeM'
            | otherwise = take nSample parsedJSeM'
          handle = S.stdout
          prover = NLI.getProver proverName $ QT.defaultProofSearchSetting {
            QT.maxDepth = Just maxDepth, 
            QT.maxTime = Just maxTime,
            QT.oracle = maybeOracle,
            QT.enableNegativeOracle = enableNegativeOracle
            }
      case style of
        I.EXPRESS -> do
          case parsedJSeM'' of
            [] -> do
              S.hPutStrLn handle $ "No JSeM data matched."
            (j:_) -> do
              let sentences = postpend (map T.fromStrict $ J.premises j) (T.fromStrict $ J.hypothesis j)
              -- Express を起動
              Express.showExpressInference displaySetting mExpressBrowser parseSetting prover [("dummy",DTT.Entity)] [] sentences
        _ -> do
          S.hPutStrLn handle $ I.headerOf style
          let -- | Process one JSeM problem, writing its output to the handle h.
              processJSeM h j = do
                let title = "JSeM-ID " ++ (StrictT.unpack $ J.jsem_id j)
                S.hPutStr h $ "[" ++ title ++ "] "
                mapM_ (StrictT.hPutStr h) $ J.premises j
                S.hPutStr h " ==> "
                StrictT.hPutStrLn h $ J.hypothesis j
                S.hPutStr h "\n"
                let sentences = postpend (map T.fromStrict $ J.premises j) (T.fromStrict $ J.hypothesis j)
                parseResult <- NLI.parseWithTypeCheck parseSetting prover [("dummy",DTT.Entity)] [] sentences
                inferenceLabels <- PPR.printParseResult h style 1 noTypeCheck False title parseResult
                let groundTruth = J.jsemLabel2YesNo $ J.answer j
                    -- The labels are listed per reading (a choice of parse trees and type check diagrams).
                    -- The prediction is the first Yes or No in this order; Unk only if every reading yields Unk.
                    prediction = case inferenceLabels of
                      [] -> J.Other
                      _  -> case dropWhile (== J.Unk) inferenceLabels of
                              [] -> J.Unk
                              (decisiveLabel:_) -> decisiveLabel
                S.hPutStrLn h $ "\nPrediction: " ++ (show prediction) ++ "\nGround truth: " ++ (show groundTruth) ++ "\n"
                return (prediction, groundTruth)
          pairs <- if jobs <= 1
            then forM parsedJSeM'' (processJSeM handle)
            else do
              -- | Process at most `jobs` problems at a time.  Each problem writes its output to a
              -- | temporary file, which is copied to the handle in the original order of the problems.
              sem <- newQSem jobs
              tmpDir <- D.getTemporaryDirectory
              workers <- forM parsedJSeM'' $ \j -> async $ bracket_ (waitQSem sem) (signalQSem sem) $
                bracket (S.openTempFile tmpDir "lightblue-jsem.txt")
                        (\(path,h) -> S.hClose h >> D.removeFile path)
                        (\(path,h) -> do
                           pair <- processJSeM h j
                           S.hClose h
                           output <- StrictT.readFile path
                           return (output, pair))
              forM workers $ \worker -> do
                (output, pair) <- wait worker
                StrictT.hPutStr handle output
                S.hFlush handle
                return pair
          T.putStrLn $ T.fromStrict $ NLP.showClassificationReport 5 pairs -- 5: the length of the labels shown in the confusion matrix (the former default)
          S.hPutStrLn handle $ I.footerOf style
    -- | 
    -- | Numeration command
    -- | 
    lightblueMainLocal Numeration parseSetting@CP.ParseSetting{..} contents = do
      let handle = S.stdout
          sentences = T.lines contents
      S.hPutStrLn handle $ I.headerOf style
      case langOptions of
        JpOptions{} -> 
          mapM_ (\(sid,sentence) -> do
            let sentence' = JLEX.purifyText langOptions sentence
            analysis <- morphAnalyzer langOptions sentence'
            (_,numeration) <- JLEX.setupLexicon langOptions sentence' analysis
            S.hPutStrLn handle $ I.interimOf style $ "[" ++ (show sid) ++ "]"
            mapM_ ((T.hPutStrLn handle) . (I.printLexicalItem style)) numeration
            ) $ zip ([1..]::[Int]) sentences
        EnOptions{} -> 
          putStrLn "English version of printNumeration function will be implemented soon."
      S.hPutStrLn handle $ I.footerOf style
    -- |
    -- | Demo command (sequential parsing of a given corpus)
    -- |
    lightblueMainLocal Demo parseSetting contents = processCorpus parseSetting $ T.lines contents
    -- |
    -- | Other commands
    -- |
    lightblueMainLocal Version _ _ = showVersion
    lightblueMainLocal Stat _ _ = showStat
    lightblueMainLocal Test _ _ = test
    -- -- |
    -- -- | Debug 
    -- -- |
    -- --lightblueMainLocal (Debug i j) contents = do
    -- lightblueMainLocal (Debug _ _) contents = do
    --   parsedJSeM <- J.xml2jsemData $ T.toStrict contents
    --   let sentences = T.lines contents
    --   forM_ () $ 
    --     (\(_,sentence) -> do
    --       chart <- CP.parse (CP.ParseSetting jpOptions morphaName beamW nParse nTypeCheck nProof True Nothing Nothing False False) sentence
    --       --let filterednodes = concat $ map snd $ filter (\((x,y),_) -> i <= x && y <= j) $ M.toList chart
    --       --I.printNodes S.stdout I.HTML sid sentence False filterednodes
    --       mapM_ (\((x,y),node) -> do
    --                               S.putStr $ "(" ++ (show x) ++ "," ++ (show y) ++ ") "
    --                               if null node
    --                                  then S.putStrLn ""
    --                                  else T.putStrLn $ T.toText $ CP.cat $ head node
    --                               ) $ M.toList chart
    --       ) $ zip ([0..]::[Int]) sentences
    -- --
    -- -- | Treebank Builder
    -- --
    -- lightblueMainLocal Treebank contents = do
    --   I.treebankBuilder beamw $ T.lines contents

postpend :: [a] -> a -> [a]
postpend [] y = [y]
postpend (x:xs) y = x:(postpend xs y)

-- |
-- | lightblue --version
-- |
showVersion :: IO ()
showVersion = do
  T.putStr "lightblue version: "
  lightbluepath <- E.getEnv "LIGHTBLUE"
  cabal <- T.readFile $ lightbluepath ++ "lightblue.cabal"
  T.putStrLn $ last $ T.words $ head $ filter (T.isPrefixOf "version:") $ T.lines cabal

-- |
-- | lightblue --status
-- |
showStat :: IO ()
showStat = do
  putStrLn "lightblue: "
  putStr "  "
  putStr $ show $ length $ JLEX.emptyCategories
  putStrLn " empty categories from CCG book (Bekki 2010)"
  putStr "  "
  putStr $ show $ length $ JLEX.myLexicon
  putStrLn " lexical entries for closed words from CCG book (Bekki 2010)"
  jumandicpath <- E.getEnv "LIGHTBLUE"
  jumandic <- T.readFile $ jumandicpath ++ "src/Parser/Language/Japanese/Juman/Juman.dic"
  putStr "  "
  putStr $ show $ length $ T.lines jumandic
  putStrLn " lexical entries for open words from JUMAN++ dictionary + Kyoto case frame"

-- | lightblue --test
-- | 
test :: IO ()
test = do
  let signature = [("f", DTT.Pi DTT.Entity DTT.Type)]
      context = []
      termM = UDTT.Sigma UDTT.Entity (UDTT.App (UDTT.Con "f") (UDTT.Var 0))
      typeA = DTT.Type
      tcq = UDTT.Judgment signature context termM typeA
      prover = NLI.getProver NLI.Wani QT.defaultProofSearchSetting
  typeCheckResults <- toList $ typeCheck (prover QT.AllProof) False tcq
  T.putStrLn $ I.startMathML
  T.putStrLn $ I.toMathML $ DTTwN.fromDeBruijnSignature signature
  T.putStrLn $ I.endMathML
  putStrLn $ I.interimOf I.HTML ""
  T.putStrLn $ I.startMathML
  T.putStrLn $ I.toMathML $ fmap DTTwN.fromDeBruijnJudgment $ head typeCheckResults
  T.putStrLn $ I.endMathML

-- | lightblue demo
-- |
processCorpus :: CP.ParseSetting -> [T.Text] -> IO()
processCorpus ps@CP.ParseSetting{..} contents = do
    start <- Time.getCurrentTime
    --let parseSetting = CP.ParseSetting langOptions beamW 1 1 1 True Nothing Nothing False False
    (i,j,k,total) <- L.foldl' (parseSentence ps) (return (0,0,0,0)) $ filter isSentence contents
    stop <- Time.getCurrentTime
    let totaltime = Time.diffUTCTime stop start
    mapM_ (S.hPutStr S.stdout) [
      "Results: Full:Partial:Error = ",
      show i,
      ":",
      show j,
      ":",
      show k,
      ", Full/Total = ",
      show i,
      "/",
      show total,
      " (",
      show ((fromRational ((toEnum i % toEnum total)*100))::F.Fixed F.E3),
      "%)\n",
      "Execution Time: ",
      show totaltime,
      " (average: ",
      show ((fromRational ((toEnum (fromEnum totaltime)) % toEnum (total*1000000000000)))::F.Fixed F.E3),
      "s/sentence)\n"
      ]
    where isSentence t = not (T.null t || "（" `T.isSuffixOf` t)

parseSentence :: CP.ParseSetting
                 -> IO(Int,Int,Int,Int) -- ^ (The number of fully succeeded, partially succeeded, failed, and total parses)
                 -> T.Text              -- ^ A next sentence to parse
                 -> IO(Int,Int,Int,Int)
parseSentence ps@CP.ParseSetting{..} score sentence = do
  (i,j,k,total) <- score
  S.putStr $ "[" ++ show (total+1) ++ "] "
  T.putStrLn sentence
  chart <- CP.parse ps sentence
  case CP.extractParseResult beamWidth chart of
    CP.Full nodes -> 
       do
       T.putStrLn $ T.toText $ head $ nodes
       T.putStr $ T.concat ["Fully parsed, Full:Partial:Failed = ", T.pack (show $ i+1), ":", T.pack (show j), ":", T.pack (show k), ", Full/Total = ", T.pack (show $ i+1), "/", T.pack (show $ total+1), " ("] 
       S.putStrLn $ percent (i+1,total+1) ++ "%)\n"
       return (i+1,j,k,total+1)
    CP.Partial nodes -> 
       do
       T.putStrLn $ T.toText $ head $ nodes
       T.putStr $ T.concat ["Partially parsed, Full:Partial:Failed = ", T.pack (show i), ":", T.pack (show $ j+1), ":", T.pack (show k), ", Full/Total = ", T.pack (show $ i+1), "/", T.pack (show $ total+1), " ("]
       S.putStrLn $ percent (i,total+1) ++ "%)\n"
       return (i,j+1,k,total+1)
    CP.Failed ->
       do
       T.putStr $ T.concat ["Failed, Full:Partial:Failed = ", T.pack (show i), ":", T.pack (show $ j), ":", T.pack (show $ k+1), ", Full/Total = ", T.pack (show $ i+1), "/", T.pack (show $ total+1), " ("]
       S.putStrLn $ percent (i,total+1) ++ "%)\n"
       return (i,j,k+1,total+1)

percent :: (Int,Int) -> String
percent (i,j) = if j == 0
                   then show (0::F.Fixed F.E2)
                   else show ((fromRational (toEnum i % toEnum j)::F.Fixed F.E2) * 100)
