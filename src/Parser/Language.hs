{-|
Module      : Parser.Language
Copyright   : (c) Daisuke Bekki, 2023
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta

Language settings
-}
module Parser.Language (
  LangOptions(..)
  ) where

import GHC.Int                          --base
import qualified Data.Char as C         --base
import qualified Parser.Language.Japanese.Juman.Dictionary as JD --lightblue
import qualified Data.Text.Lazy as T    --text
import qualified Parser.CCG as CCG      --lightblue
import qualified Parser.Language.Japanese.Juman.Resident as RS --lightblue
import qualified Parser.Language.Japanese.Filter as JFilter     --lightblue
import qualified Parser.KWJA as KW      --parserModules

-- | Languages
-- data Language = Japanese | English deriving (Eq,Show)
-- instance Read Language where
--   readsPrec _ r =
--     [(Japanese,s) | (x,s) <- lex r, map C.toLower x == "japanese"]
--     ++ [(English,s) | (x,s) <- lex r, map C.toLower x == "english"]

-- | Language options
data LangOptions = JpOptions {
  --name :: Language
  existDelimiter :: Bool
  , symbolsToIgnore :: T.Text
  , punctuations :: T.Text
  , periods :: T.Text
  , longestWordLength :: Int64
  , baseLexicon :: [CCG.Node]
  , emptyCategories :: [CCG.Node] 
  , jumanDic :: JD.JumanDic
  , morphaName :: RS.MorphAnalyzerName
  , morphAnalyzer :: T.Text -> IO [KW.KWJAData] -- ^ morphological analysis of a sentence
  , nodeFilterBuilder :: [KW.KWJAData] -> T.Text -> IO JFilter.Filter -- ^ filter for CCG nodes, given the morphological analysis
  } | EnOptions { 
  --name :: Language
  existDelimiter :: Bool
  , punctuations :: T.Text
  , periods :: T.Text
  , emptyCategories :: [CCG.Node]
  , longestWordLength :: Int64
  , nodeFilterBuilder :: [KW.KWJAData] -> T.Text -> IO JFilter.Filter -- ^ filter for CCG nodes, given the morphological analysis
  } 
