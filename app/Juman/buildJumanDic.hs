{-|
Module      : Main
Copyright   : (c) Daisuke Bekki, 2026
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta
AI-policy   : AI-generated

Builds the Japanese dictionary of lightblue (Juman.dic) from the Juman dictionary files
and the Kyoto University case frame data. Neither of the two is part of lightblue.

All the results are written to the standard output: nothing is written to Juman.dic
unless the output is redirected to it.
-}
module Main where

import GHC.IO.Encoding (setLocaleEncoding,utf8) --base
import System.Environment (getArgs,getProgName)  --base
import System.Exit (exitFailure)                 --base
import qualified System.IO as S                  --base
import qualified Data.Text as T                  --text
import Parser.Language.Japanese.Juman.ParseCaseFrame (buildCaseFrame,showCaseFrame) --lightblue
import Parser.Language.Japanese.Juman.ParseJumanDic (dryRun)                        --lightblue
import Parser.Language.Japanese.Juman.ConvertJumanDic (buildJumanLexicon)           --lightblue

main :: IO ()
main = do
  setLocaleEncoding utf8
  args <- getArgs
  case args of
    ["caseframe"] -> buildCaseFrame
    ["show",word] -> showCaseFrame $ T.pack word
    ["dic",caseFrameFile,jumanppDir,jumanDir] -> buildJumanLexicon caseFrameFile jumanppDir jumanDir
    ["dryrun",jumanppDir,jumanDir] -> dryRun jumanppDir jumanDir
    _ -> do
      name <- getProgName
      S.hPutStr S.stderr $ unlines [
        "Usage:",
        "  zcat cf.20160114.xml.gz | " ++ name ++ " caseframe > KNPframe.txt",
        "      reads the case frame data (XML) and writes the case frames of verbs",
        "  " ++ name ++ " dic KNPframe.txt <jumanpp-dic-20160401> <Juman> > Juman.dic.new",
        "      converts the Juman dictionary files of the two directories",
        "  zcat cf.20160114.xml.gz | " ++ name ++ " show <word>",
        "      shows the entries of the case frame data whose headword begins with <word>",
        "  " ++ name ++ " dryrun <jumanpp-dic-20160401> <Juman>",
        "      parses the Juman dictionary files and counts the lines that are not parsed"
        ]
      exitFailure
