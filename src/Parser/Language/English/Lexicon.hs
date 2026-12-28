{-# LANGUAGE OverloadedStrings, DeriveGeneric #-}

{-|
Module      : Parser.Language.English.Lexicon
Copyright   : (c) Daisuke Bekki, 2016
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta
AI-policy   : mixed

An English CCG lexicon.
-}

module Parser.Language.English.Lexicon (
  setupLexicon
) where

import Prelude hiding (id)
import qualified GHC.Generics as G       --base
import qualified System.Environment as E --base
import qualified System.IO as IO         --base
import Data.String (fromString) --base
import qualified Data.Text as StrictT    --text
import qualified Data.Text.Lazy as T     --text
import qualified Data.Text.Lazy.IO as T  --text
import qualified Shelly as S             --shelly
import qualified Data.Aeson            as A --aeson
import qualified Data.ByteString.Char8 as B --bytestring 
import qualified Data.Yaml             as Y --yaml
import Parser.CCG                       --lightblue
--import Parser.Language 
import Parser.Language.Japanese.Templates          --lightblue
import qualified DTS.DTTdeBruijn as DTT            --lightblue
import DTS.UDTTdeBruijn as UDTT hiding (sig)       --lightblue

type DTTpreterm = DTT.Preterm
type UDTTpreterm = UDTT.Preterm
type Signature = DTT.Signature
type LexicalItems = [Node]
type Token = T.Text
type Filter = Int -> Int -> [Node] -> [Node]

-- | @AI-generated
--
-- Tags a sentence with NLTK and returns its tokens and their lexical items.
-- The tagger is run in the directory $LIGHTBLUE, so that a local Python
-- environment there (e.g. by pyenv's .python-version) is used, and the sentence
-- is passed through the standard input.
setupLexicon :: T.Text -> IO ([Token], LexicalItems)
setupLexicon sentence = do
  lightbluepath <- E.getEnv "LIGHTBLUE"
  let nltkScript = lightbluepath ++ "src/Parser/Language/English/nltk_pos_tagger.py"
  output <- S.shelly $ S.silently $ do
    S.cd $ S.fromText $ StrictT.pack lightbluepath
    S.setStdin $ T.toStrict sentence
    S.run "python" [StrictT.pack nltkScript]
  let nltkWords = (A.decode $ fromString $ StrictT.unpack output) :: Maybe [NLTKword]
  case nltkWords of
    Just nltkWords' -> do
      let tokens = map word nltkWords'
          lexicon = (concat $ map fromNLTKtoCCG nltkWords') ++ complexWords
      return (tokens, lexicon)
    Nothing -> do
      T.hPutStrLn IO.stderr $ T.concat ["Error in NLTK pos tagging: ", sentence]
      return ([], [])

-- | @AI-generated
--
-- A word tagged by NLTK. The lemma is absent when the tagger gives none.
data NLTKword = NLTKword {
  word :: T.Text
  , pos :: T.Text
  , lemma :: Maybe T.Text
  } deriving (Eq, Show, G.Generic)

instance A.FromJSON NLTKword

mylex :: [T.Text] -> T.Text -> Cat -> (UDTT.Preterm, Signature) -> [Node]
mylex wds num cat' (sem',sig') = [(lexicalitem wd num 100 cat' (sem',sig')) | wd <- wds ]

sid :: UDTT.Preterm
sid = UDTT.Lam (UDTT.Var 0)

terminator :: UDTT.Preterm
terminator = UDTT.Ann (UDTT.Lam UDTT.Top) (DTT.Pi DTT.Entity DTT.Type)

-- | @AI-generated
--
-- Lexical items for an NLTK (Penn Treebank) word, part-of-speech tag and lemma.
-- Categories carry no syntactic features (stage 1 of the English grammar).
-- Noun phrases are type-raised, @T/(T\\NP)@ for subjects and @T\\(T/NP)@ for objects,
-- and predicate names are lemmas with a suffix for the part of speech and the arguments,
-- so that a name has only one type in a signature: @/n@ (common nouns), @/i@ and @/t@ (intransitive
-- and transitive verbs), @/s@ (verbs with a clause or an infinitive), @/os@ (with an object and an
-- infinitive), @/a@ (adjectives), @/num@ (numerals), @/adv@ (adverbs), @/p@ (prepositions) and
-- @/q@ (quantifiers). Proper names, and the predicates in background axioms such as @female@, have none.
fromNLTKtoCCG :: NLTKword -> [Node]
fromNLTKtoCCG (NLTKword w p lm) = case p of
  _ | lw `elem` ["n't","not"] && p == "RB" -> lx "RB" (vp `SL` vp) negOperator2
    | lw == "either" -> lx p (s `SL` s `SL` CONJ `SL` s) eitherSR  -- NLTK tags it as CC or DT
  "NNP"  -> nounPhrase properNameWithAxioms
  "NNPS" -> nounPhrase properNameWithAxioms
  "PRP"  -> pronoun
  "PRP$" -> dets (possessiveSR owner) ++ (if lw == "her" then object (\c -> c) pronSR else [])  -- "makes her/PRP$ bored"
  "POS"  -> genitive
  "DT"   -> determiner
  "PDT"  -> determiner
  "NN"   -> lx "NN" N (commonNounWithAxioms l) ++ bareNoun 96 ++ (if l /= lw then mistaggedVerb else [])  -- "walks" as NN
  "NNS"  -> lx "NNS" N (commonNounWithAxioms l) ++ bareNoun 97 ++ mistaggedVerb
  "RP"   -> [lexicalitem w "RP" 99 (vp `BS` vp) (adverbSR (l./"adv"))]  -- below the phrasal verbs in complexWords
  "JJ"   -> adjectiveEntries
  "JJR"  -> adjectiveEntries
  "JJS"  -> adjectiveEntries
  "CD"   -> lx "CD" (N `SL` N) (attributiveSR (l./"num")) ++ bareModifier (l./"num")
  "MD"   -> lx "MD" (vp `SL` vp) (sid,[])
  "TO"   -> lx "TO" (vp `SL` vp) (sid,[]) ++ preposition
  "IN"   -> case lw of
              "if"   -> lx "IN" ((s `SL` s) `SL` s) conditionalSR
              "that" -> lx "IN" (s `SL` s) (sid,[])
              _      -> preposition
  "RB"   -> [lexicalitem w "RB" 99 (vp `BS` vp) (adverbSR (l./"adv"))]  -- below the phrasal verbs ("sat down" with down/RB)
  "WP"   -> relativePronoun
  "WP$"  -> lx p (relative vp `SL` N) whoseSR ++ lx p (relative (s `SL` np) `SL` N) whoseSR
  "WDT"  -> relativePronoun ++ (if lw == "that" then lx "WDT" (s `SL` s) (sid,[]) else [])
  "CC"   -> case lw of
              "and"    -> lx "CC" CONJ andSR
              "but"    -> lx "CC" CONJ andSR
              "or"     -> lx "CC" CONJ orSR
              _        -> lx "_" PUNCT (sid,[])
  "."    -> lx "." PERIOD (sid,[])
  _ | p `elem` ["VB","VBD","VBG","VBN","VBP","VBZ"] -> verbEntries
    | otherwise -> lx "_" PUNCT (sid,[])
  where
    lw = T.toLower w
    l = case lm of
          Just x | not (T.null x) -> T.toLower x
          _ -> lw
    lx src cat' sr = mylex [w] src cat' sr
    name ./ suffix = T.concat [name, "/", suffix]
    -- categories
    s = S []
    np = NP []
    vp = s `BS` np
    tv = T True 1 s
    subjNP = tv `SL` (tv `BS` np)
    objNP = tv `BS` (tv `SL` np)
    detSubj = subjNP `SL` N
    nounPhrase sr = lx p subjNP sr ++ object (\c -> c) sr
    dets sr = lx p detSubj sr ++ object (`SL` N) sr
    -- objects. The type-raised category T\(T/NP) also lets an indefinite in an if-clause take scope
    -- over the whole conditional, with T=S/S ("If a farmer owns a donkey, ..."), so it is scored below
    -- its instances for the objects of verbs and prepositions, which take scope locally.
    -- The one for N\N is slightly lower, not to duplicate the object of a verb in a relative clause.
    object f sr = concat [scored sc (lx p (f (x `BS` (x `SL` np))) sr) | (x,sc) <- [(vp,100), (vp `BS` vp,100), (N `BS` N,99.5)]]
                  ++ scored 99 (lx p (f objNP) sr)
    -- proper names, with stopgap axioms on the gender of the first names in the example sentences,
    -- such as @John_male : male(John)@, for the pronouns "he" and "she"
    properNameWithAxioms = let (sr, sg) = properNameSR w in (sr, sg ++ nameAxioms)
    nameAxioms
      | w `elem` ["John","Bill","Henry","Otto","Phineas"] = nameIs "male"
      | w `elem` ["Mary","Sue","Susan"] = nameIs "female"
      | otherwise = []
    nameIs q = [(T.concat [w, "_", q], DTT.App (DTT.Con q) (DTT.Con w)), (q, DTT.Pi DTT.Entity DTT.Type)]
    -- bare nouns ("apples", "three years", "red apples"), read existentially. An adjective or
    -- a numeral that begins a bare noun phrase also does the work of the determiner.
    -- They are scored below the ordinary entries, so that they are used only when needed.
    bareNoun sc = scored sc $ nounPhrase bareNounSR
    bareNounSR = let (n, sg) = commonNounWithAxioms l in (betaReduce $ App (fst existentialSR) n, sg)
    bareModifier op = scored 98 $ dets (bareModifierSR op)
    bareModifierSR op = let (m, sg) = attributiveSR op in (Lam (betaReduce $ App (fst existentialSR) (App m (Var 0))), sg)
    -- third person singular verbs that NLTK mistakes for nouns ("Mary loves/NNS", "a farmer walks/NN")
    mistaggedVerb
      | T.isSuffixOf "s" lw && not (T.isSuffixOf "ss" lw) = scored 99 $ fromNLTKtoCCG (NLTKword w "VBZ" (Just verbLemma))
      | otherwise = []
    -- the lemma given with NNS is that of a noun ("considers"), so the verbal ending is removed here
    verbLemma
      | T.isSuffixOf "ies" lw && T.length lw > 4 = T.append (T.dropEnd 3 lw) "y"
      | any (`T.isSuffixOf` lw) ["sses","shes","ches","xes","zzes","oes"] = T.dropEnd 2 lw
      | otherwise = T.dropEnd 1 lw
    scored sc = map (\node -> node {score = score node * sc / 100})
    -- pronouns
    pronoun
      | lw `elem` ["he","she","i","we","they"] = lx "PRP" subjNP pronSR
      | lw `elem` ["him","me","us","them","himself","herself","itself","themselves","myself","ourselves","yourself"] = object (\c -> c) pronSR
      | otherwise = nounPhrase pronSR  -- you, her
    pronSR = (Lam (App (Var 0) (pronTerm lw)), pronSig lw)
    pronTerm :: T.Text -> UDTT.Preterm
    pronTerm x
      | x `elem` ["he","him","himself"] = constrained (App (Con "male") (Var 0))
      | x `elem` ["she","her","herself"] = constrained (App (Con "female") (Var 0))
      | x `elem` ["it","itself"] = constrained (Pi (App (Con "human") (Var 0)) Bot)
      | otherwise = Asp Entity
    pronSig x
      | x `elem` ["he","him","himself","his"] = [("male", DTT.Pi DTT.Entity DTT.Type)]
      | x `elem` ["she","her","herself","hers"] = [("female", DTT.Pi DTT.Entity DTT.Type)]
      | x `elem` ["it","itself","its"] = [("human", DTT.Pi DTT.Entity DTT.Type)]
      | otherwise = []
    constrained c = Proj Fst (Asp (Sigma Entity c))
    owner = case lw of
              "his" -> pronTerm "he"
              "her" -> pronTerm "she"
              "its" -> pronTerm "it"
              _     -> Asp Entity
    -- \n.\p.\v. p(π1 @(x:entity)×(nx⊤ × poss(x,owner))) v
    possessiveSR o = ((Lam (Lam (Lamvec (Appvec 0 (App (Var 1) (possessed (Var 3) o)))))), possSig : pronSig lw)
    -- π1 @(x:entity)×(nx⊤ × poss(x,o)), where n is given under x, and o under x and the proof of nx⊤
    possessed n o = Proj Fst (Asp (Sigma Entity (Sigma (App (App n (Var 0)) terminator) (App (App (Con "poss") (Var 1)) o))))
    possSig = ("poss", DTT.Pi DTT.Entity (DTT.Pi DTT.Entity DTT.Type))
    -- the genitive 's: (X/N)\X, where X is a noun phrase ("John's dog") or a relative
    -- pronoun with its noun ("whose guardian's employer")
    genitive = concat [lx p ((x `SL` N) `BS` x) genitiveSR | x <- [subjNP, relative vp, relative (s `SL` np)]]
               ++ object (\x -> (x `SL` N) `BS` x) genitiveSR
    -- \q.\n.\p.q(\y.p(π1 @(x:entity)×(nx⊤ × poss(x,y))))
    genitiveSR = ((Lam (Lam (Lam (App (Var 2) (Lam (App (Var 1) (possessed (Var 3) (Var 2)))))))), [possSig])
    -- determiners
    determiner
      | lw `elem` ["a","an"] = dets existentialSR ++ lx p (vp `SL` N) predicativeSR
      | lw == "some" = dets existentialSR
      | lw `elem` ["every","each","any"] = dets universalSR
      | lw == "all" = dets universalSR ++ scored 99 (lx p (vp `SL` vp) (sid,[]))  -- floating ("They are all junior"), vacuous until plurals are treated
      | lw == "no" = dets negativeSR
      | lw `elem` ["the","this","that","these","those"] = dets definiteSR
      | lw `elem` ["few","many","most"] = dets (generalizedQuantifierSR (l./"q"))
      | otherwise = dets existentialSR
    -- \n.\p.\v.(u:(x:entity)×nx⊤)×p(π1u)v
    existentialSR = ((Lam (Lam (Lamvec (Sigma (Sigma Entity (App (App (Var 3) (Var 0)) terminator)) (Appvec 1 (App (Var 2) (Proj Fst (Var 0)))))))), [])
    -- predicative indefinite (as in "is a holiday"): \n.\x.\c.nxc
    predicativeSR = ((Lam (Lam (Lam (App (App (Var 2) (Var 1)) (Var 0))))), [])
    -- \n.\p.\v.(u:(x:entity)×nx⊤)→p(π1u)v
    universalSR = ((Lam (Lam (Lamvec (Pi (Sigma Entity (App (App (Var 3) (Var 0)) terminator)) (Appvec 1 (App (Var 2) (Proj Fst (Var 0)))))))), [])
    -- \n.\p.\v.¬((u:(x:entity)×nx⊤)×p(π1u)v)
    negativeSR = ((Lam (Lam (Lamvec (Pi (Sigma (Sigma Entity (App (App (Var 3) (Var 0)) terminator)) (Appvec 1 (App (Var 2) (Proj Fst (Var 0))))) Bot)))), [])
    -- \n.\p.\v.p(π1 @(x:entity)×nx⊤)v
    definiteSR = ((Lam (Lam (Lamvec (Appvec 0 (App (Var 1) (Proj Fst (Asp (Sigma Entity (App (App (Var 3) (Var 0)) terminator))))))))), [])
    -- adjectives
    adjectiveEntries
      | lw `elem` ["few","many","most"] = dets (generalizedQuantifierSR (l./"q"))
      | otherwise = lx p vp (predSR 1 (l./"a")) ++ lx p (N `SL` N) (attributiveSR (l./"a")) ++ bareModifier (l./"a")
    -- \n.\x.\c.(nxc)×((s:entity)×op(x,s))
    attributiveSR op = ((Lam (Lam (Lam (Sigma (App (App (Var 2) (Var 1)) (Var 0)) (Sigma Entity (App (App (Con op) (Var 3)) (Var 0))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity DTT.Type))])
    -- \p.\x.\c.px(\e.op(e)×ce)
    adverbSR op = ((Lam (Lam (Lam (App (App (Var 2) (Var 1)) (Lam (Sigma (App (Con op) (Var 0)) (App (Var 2) (Var 1)))))))), [(op, DTT.Pi DTT.Entity DTT.Type)])
    -- prepositions: (S\NP)\(S\NP)/NP and N\N/NP
    preposition = lx p ((vp `BS` vp) `SL` np) (vpPrepSR (l./"p")) ++ lx p ((N `BS` N) `SL` np) (nPrepSR (l./"p"))
    -- \y.\p.\x.\c.px(\e.op(e,y)×ce)
    vpPrepSR op = ((Lam (Lam (Lam (Lam (App (App (Var 2) (Var 1)) (Lam (Sigma (App (App (Con op) (Var 0)) (Var 4)) (App (Var 2) (Var 1))))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity DTT.Type))])
    -- \y.\n.\x.\c.(nxc)×op(x,y)
    nPrepSR op = ((Lam (Lam (Lam (Lam (Sigma (App (App (Var 2) (Var 1)) (Var 0)) (App (App (Con op) (Var 2)) (Var 4))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity DTT.Type))])
    -- \p.\q.\c.(u:p⊤)→qc
    conditionalSR = ((Lam (Lam (Lam (Pi (App (Var 2) terminator) (App (Var 2) (Var 1)))))), [])
    -- relative pronouns: N\N/(S\NP) and N\N/(S/NP); \p.\n.\x.\c.(nxc)×(px⊤)
    relativePronoun = lx p (relative vp) relativeSR ++ lx p (relative (s `SL` np)) relativeSR
    relative x = (N `BS` N) `SL` x
    relativeSR = ((Lam (Lam (Lam (Lam (Sigma (App (App (Var 2) (Var 1)) (Var 0)) (App (App (Var 4) (Var 2)) terminator)))))), [])
    -- \m.\p.\n.\x.\c.(nxc)×p(π1 @(y:entity)×(my⊤ × poss(y,x)))⊤
    whoseSR = ((Lam (Lam (Lam (Lam (Lam (Sigma (App (App (Var 2) (Var 1)) (Var 0)) (App (App (Var 4) (possessed (Var 6) (Var 4))) terminator))))))), [possSig])
    eitherSR = ((Lam (Lam (Lam (Lam (App (App (Var 2) (App (Var 3) (Var 0))) (App (Var 1) (Var 0))))))), [])
    -- verbs
    verbEntries
      | l == "be" = lx p (vp `SL` np) copulaSR ++ lx p (vp `SL` vp) (sid,[])
      | l `elem` ["do","have"] = lx p (vp `SL` vp) (sid,[]) ++ basicVerb
      | lw == "wan na" = lx p (vp `SL` vp) (subjectControlSR "want/s")
      | otherwise = basicVerb
                    ++ (if l `elem` attitudeVerbs then lx p (vp `SL` s) (clausalSR (l./"s")) else [])
                    ++ (if l `elem` subjectControlVerbs then lx p (vp `SL` vp) (subjectControlSR (l./"s")) else [])
                    ++ (if l `elem` objectControlVerbs then lx p ((vp `SL` vp) `SL` np) (objectControlSR (l./"os")) else [])
                    ++ (if l `elem` raisingToObjectVerbs then lx p ((vp `SL` vp) `SL` np) (raisingToObjectSR (l./"s")) else [])
    basicVerb = lx p vp (predSR 1 (l./"i")) ++ lx p (vp `SL` np) (transitiveSR (l./"t"))
                ++ (if p == "VBN" then lx p vp (passiveSR (l./"t")) else [])
    -- passive participle: \x.\c.(e:entity)×(y:entity)×op(y,x,e)×ce
    passiveSR op = ((Lam (Lam (Sigma Entity (Sigma Entity (Sigma (App (App (App (Con op) (Var 0)) (Var 3)) (Var 1)) (App (Var 3) (Var 2))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity (DTT.Pi DTT.Entity DTT.Type)))])
    attitudeVerbs = ["believe","think","claim","say","know","consider","doubt","expect","hope","tell","suppose"]
    subjectControlVerbs = ["try","want","hope","decide","promise","expect","refuse","plan","stop","begin","start","like"]
    objectControlVerbs = ["persuade","ask","tell","promise","force","allow"]
    raisingToObjectVerbs = ["believe","consider","expect","want","make"]  -- "make" also with an adjective ("makes her bored")
    -- \y.\x.\c.(e:entity)×op(x,y,e)×ce
    transitiveSR op = ((Lam (Lam (Lam (Sigma Entity (Sigma (App (App (App (Con op) (Var 2)) (Var 3)) (Var 0)) (App (Var 2) (Var 1))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity (DTT.Pi DTT.Entity DTT.Type)))])
    -- \p.\x.\c.(e:entity)×op(x,p⊤,e)×ce
    clausalSR op = ((Lam (Lam (Lam (Sigma Entity (Sigma (App (App (App (Con op) (Var 2)) (App (Var 3) terminator)) (Var 0)) (App (Var 2) (Var 1))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Type (DTT.Pi DTT.Entity DTT.Type)))])
    -- \p.\x.\c.(e:entity)×op(x,px⊤,e)×ce
    subjectControlSR op = ((Lam (Lam (Lam (Sigma Entity (Sigma (App (App (App (Con op) (Var 2)) (App (App (Var 3) (Var 2)) terminator)) (Var 0)) (App (Var 2) (Var 1))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Type (DTT.Pi DTT.Entity DTT.Type)))])
    -- \y.\p.\x.\c.(e:entity)×op(x,y,p(controller)⊤,e)×ce, where the controller is x for "promise" and y otherwise
    objectControlSR op = ((Lam (Lam (Lam (Lam (Sigma Entity (Sigma (App (App (App (App (Con op) (Var 2)) (Var 4)) (App (App (Var 3) (Var (if l == "promise" then 2 else 4))) terminator)) (Var 0)) (App (Var 2) (Var 1)))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity (DTT.Pi DTT.Type (DTT.Pi DTT.Entity DTT.Type))))])
    -- \y.\p.\x.\c.(e:entity)×op(x,py⊤,e)×ce, where y is not an argument of op ("John believes him to be honest")
    raisingToObjectSR op = ((Lam (Lam (Lam (Lam (Sigma Entity (Sigma (App (App (App (Con op) (Var 2)) (App (App (Var 3) (Var 4)) terminator)) (Var 0)) (App (Var 2) (Var 1)))))))), [(op, DTT.Pi DTT.Entity (DTT.Pi DTT.Type (DTT.Pi DTT.Entity DTT.Type)))])
    -- \y.\x.\c.(u:x=y)×cu
    copulaSR = ((Lam (Lam (Lam (Sigma (Eq Entity (Var 1) (Var 2)) (App (Var 1) (Var 0)))))), [])

-- | @AI-generated
--
-- Lexical items for multi-word expressions that the part-of-speech tags do not
-- put together, such as phrasal verbs and compound nouns.
complexWords :: [Node]
complexWords = concat [
  mylex ["walk in","walks in","walked in"] "comp" vp (predSR 1 "walk_in/i"),
  mylex ["come in","comes in","came in"] "comp" vp (predSR 1 "come_in/i"),
  mylex ["sit down","sits down","sat down"] "comp" vp (predSR 1 "sit_down/i"),
  fromNLTKtoCCG (NLTKword "wan na" "VBP" (Just "want")),  -- "wanna", as NLTK divides it
  mylex ["assistant professor","assistant professors"] "comp" N (commonNounWithAxioms "assistant_professor"),
  -- expletive "it" (as in "it is a holiday"), limited to "it is a N" until features
  -- can tell it from the anaphoric one: \n.\c.n(it)(c), where "it" is a constant
  mylex [T.unwords [i,b,d] | i <- ["it","It"], b <- ["is","was"], d <- ["a","an"]] "comp" (S [] `SL` N) itIsSR,
  mylex [T.unwords [i,b,neg,d] | i <- ["it","It"], b <- ["is","was"], neg <- ["not","n't"], d <- ["a","an"]] "comp" (S [] `SL` N) itIsNotSR
  ]
  where vp = S [] `BS` NP []
        itIs = App (App (Var 1) (Con "it")) (Var 0)
        itIsSR = (Lam (Lam itIs), [("it", DTT.Entity)])
        itIsNotSR = (Lam (Lam (Pi itIs Bot)), [("it", DTT.Entity)])

-- | @AI-generated
--
-- The semantic representation of a common noun, whose signature also carries
-- the background axioms about the noun (see `backgroundAxioms`).
commonNounWithAxioms :: T.Text -> (UDTTpreterm, Signature)
commonNounWithAxioms n = let (sr, sg) = commonNounSR (T.append n "/n") in (sr, sg ++ backgroundAxioms n)

-- | @AI-generated
--
-- Background axioms about a common noun, given as constants in the signature.
-- A tentative way to give background knowledge until it is designed properly:
-- for example, "woman" brings @woman_female : (x:entity)->(s:entity)->woman/n(x,s)->female(x)@,
-- which lets the pronoun "she" find a woman as its antecedent. Likewise, "donkey" brings
-- @donkey_not_human : (x:entity)->(s:entity)->donkey/n(x,s)->¬human(x)@ for the pronoun "it".
backgroundAxioms :: T.Text -> Signature
backgroundAxioms n
  | n `elem` ["woman","girl","professor","assistant_professor"] = implies "female"
  | n `elem` ["man","boy"] = implies "male"
  | n == "farmer" = implies "male"  -- false in general: a stopgap to see how "he" behaves in donkey sentences
  | n `elem` ["donkey","car","hobby"] = excludes "human"
  | otherwise = []
  where
    -- (x:entity)->(s:entity)->n/n(x,s)->q(x)
    implies q = axiom (T.concat [n, "_", q]) q (DTT.App (DTT.Con q) (DTT.Var 2))
    -- (x:entity)->(s:entity)->n/n(x,s)->¬q(x)
    excludes q = axiom (T.concat [n, "_not_", q]) q (DTT.Pi (DTT.App (DTT.Con q) (DTT.Var 2)) DTT.Bot)
    axiom name q consequent =
      [ (name, DTT.Pi DTT.Entity (DTT.Pi DTT.Entity (DTT.Pi (DTT.App (DTT.App (DTT.Con (T.append n "/n")) (DTT.Var 1)) (DTT.Var 0)) consequent)))
      , (q, DTT.Pi DTT.Entity DTT.Type) ]
