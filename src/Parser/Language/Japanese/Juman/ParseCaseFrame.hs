{-# OPTIONS -Wall #-}
{-# LANGUAGE OverloadedStrings #-}

{-|
Module      : Parser.Language.Japanese.Juman.ParseCaseFrame
Copyright   : (c) Daisuke Bekki, 2026
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta
AI-policy   : AI-generated

Reads the Kyoto University case frame data (XML) from the standard input
and writes the case frames of verbs to the standard output, one predicate a line:

> 哀願/あいがん	ガニト#ガニ

A frame is a string of ガ, ヲ, ニ, ト (a clausal ト argument) and ヨ (によって),
in the order of the arguments in the XML. The frames of a predicate are separated by #,
the last frame of the XML first.

The XML is read as a stream (xml-conduit), so the input may be piped from zcat
and the memory in use does not grow with the size of the input.

This module replaces the one written with hexpat (Text.XML.Expat.SAX), and is meant
to give the same output.
-}

module Parser.Language.Japanese.Juman.ParseCaseFrame (
  buildCaseFrame
  , showCaseFrame
  , caseFrames
  ) where

import qualified System.IO as S                 --base
import qualified Data.Text as T                 --text
import qualified Data.Text.IO as T              --text
import Conduit (ConduitT,await,yield,runConduit,(.|),sourceHandle,mapM_C,liftIO) --conduit
import Data.XML.Types (Event(..),Content(..),Name(..)) --xml-types
import qualified Text.XML.Stream.Parse as X     --xml-conduit

-- | Reads the XML from the standard input and writes the case frames to the standard output.
buildCaseFrame :: IO ()
buildCaseFrame =
  runConduit $ sourceHandle S.stdin .| X.parseBytes X.def .| caseFrames .| mapM_C T.putStrLn

-- | Reads the XML from the standard input and writes the entries
-- whose headword begins with the given word to the standard output, as they are in the XML.
showCaseFrame :: T.Text -> IO ()
showCaseFrame word =
  runConduit $ sourceHandle S.stdin .| X.parseBytes X.def .| searchEntry
  where
    searchEntry = do
      event <- await
      case event of
        Nothing -> return ()
        Just e@(EventBeginElement name attrs)
          | nameLocalName name == "entry"
          , Just headword <- lookupAttr "headword" attrs
          , word `T.isPrefixOf` headword -> liftIO (printEvent e) >> printEntry
        Just _ -> searchEntry
    printEntry = do
      event <- await
      case event of
        Nothing -> return ()
        Just e@(EventEndElement name) | nameLocalName name == "entry" -> liftIO (printEvent e) >> searchEntry
        Just e -> liftIO (printEvent e) >> printEntry

printEvent :: Event -> IO ()
printEvent event = case event of
  EventBeginElement name attrs -> do
    T.putStr $ T.concat ["<", nameLocalName name]
    mapM_ (\(n,v) -> T.putStr $ T.concat [" ", nameLocalName n, "=\"", contentText v, "\""]) attrs
    T.putStr ">"
  EventEndElement name -> T.putStr $ T.concat ["</", nameLocalName name, ">"]
  EventContent content -> T.putStr $ contentText [content]
  _ -> return ()

-- | The text of an attribute value or of a piece of character data.
-- An entity that the parser did not resolve is written back as it was.
contentText :: [Content] -> T.Text
contentText = T.concat . map text
  where text (ContentText t) = t
        text (ContentEntity e) = T.concat ["&", e, ";"]

lookupAttr :: T.Text -> [(Name,[Content])] -> Maybe T.Text
lookupAttr key attrs = case [contentText v | (n,v) <- attrs, nameLocalName n == key] of
  [] -> Nothing
  (v:_) -> Just v

-- | Turns the events of the XML into the lines of the output.
--
-- Only the entries of verbs (predtype="動") whose headword is a single predicate (no "+") are used.
-- A headword may list several predicates separated by "?"; a line is written for each of them
-- (the last one first), except for those ending in い or だ.
caseFrames :: Monad m => ConduitT Event T.Text m ()
caseFrames = outside
  where
    -- outside an entry that is used
    outside = do
      event <- await
      case event of
        Nothing -> return ()
        Just (EventBeginElement name attrs)
          | nameLocalName name == "entry"
          , Just headword <- lookupAttr "headword" attrs
          , Just predtype <- lookupAttr "predtype" attrs
          , predtype == "動"
          , not ("+" `T.isInfixOf` headword) -> inEntry headword []
        Just _ -> outside
    -- in an entry: frames are the frames read so far, the last one first
    inEntry headword frames = do
      event <- await
      case event of
        Nothing -> return ()
        Just (EventBeginElement name _) | nameLocalName name == "caseframe" -> inFrame headword frames T.empty
        Just (EventEndElement name) | nameLocalName name == "entry" -> do
          let predicates = filter (\p -> not ("い" `T.isSuffixOf` p || "だ" `T.isSuffixOf` p)) $ T.split (=='?') headword
          mapM_ (\p -> yield $ T.concat [p, "\t", T.intercalate "#" frames]) $ reverse predicates
          outside
        Just _ -> inEntry headword frames
    -- in a case frame: frame is the cases read so far
    inFrame headword frames frame = do
      event <- await
      case event of
        Nothing -> return ()
        Just (EventBeginElement name attrs)
          | nameLocalName name == "argument"
          , Just _ <- lookupAttr "frequency" attrs
          , Just cas <- lookupAttr "case" attrs ->
              case () of
                _ | cas == "ガ格" -> inFrame headword frames (T.snoc frame 'ガ')
                  | cas == "ヲ格" -> inFrame headword frames (T.snoc frame 'ヲ')
                  | cas == "ニ格" -> inFrame headword frames (T.snoc frame 'ニ')
                  | cas == "によって" -> inFrame headword frames (T.snoc frame 'ヨ')
                  | "ト格" `T.isPrefixOf` cas -> inToArgument headword frames frame False
                  | otherwise -> inFrame headword frames frame
        Just (EventEndElement name) | nameLocalName name == "caseframe" -> inEntry headword (frame:frames)
        Just _ -> inFrame headword frames frame
    -- in a ト argument: it counts as ト only when one of its fillers is a clause (補文)
    inToArgument headword frames frame clausal = do
      event <- await
      case event of
        Nothing -> return ()
        Just (EventEndElement name) | nameLocalName name == "argument" ->
          inFrame headword frames (if clausal then T.snoc frame 'ト' else frame)
        Just (EventContent content) | "補文" `T.isInfixOf` contentText [content] -> inToArgument headword frames frame True
        Just _ -> inToArgument headword frames frame clausal
