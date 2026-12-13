{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE  TypeSynonymInstances, FlexibleInstances  #-}

module DTS.Prover.Wani.BackwardRules
(
  -- * Rules
  RuleLabel(..),
  rule,
  dttruleToRuleLabel
) where

import qualified DTS.DTTdeBruijn as DdB   -- DTT
import qualified DTS.UDTTdeBruijn as UDdB
import qualified DTS.Prover.Wani.Arrowterm as A -- Aterm
import qualified Interface.Tree as UDT
import qualified DTS.QueryTypes as QT

import qualified DTS.Prover.Wani.WaniBase as WB 
import qualified DTS.Prover.Wani.Forward as F

import qualified Data.Text.Lazy as T 
import qualified Data.List as L 
import qualified Data.Maybe as M
import qualified Debug.Trace as D

import qualified Control.Monad as CM
import qualified GHC.Generics as G
import Data.Store (Store(..))

data RuleLabel =  
  PiIntro |
  PiElim |
  PiForm |
  SigmaIntro |
  SigmaForm |
  EqForm |
  Membership |
  Dne |
  Efq |
  TopIntro |
  AskOracle |
  DisjIntro |
  DisjElim |
  DisjForm |
  EnumForm |
  EnumIntro |
  EnumElim
  deriving (Eq, Show, Read, G.Generic, Store, Enum, Bounded, Ord)

dttruleToRuleLabel :: QT.DTTrule -> Maybe RuleLabel
dttruleToRuleLabel rule = case rule of
  QT.Var -> Just Membership
  QT.Con -> Just Membership
  QT.TypeF -> Nothing
  QT.Conv -> Nothing
  QT.WK -> Nothing
  QT.PiF -> Just PiForm
  QT.PiI -> Just PiIntro
  QT.PiE -> Just PiElim
  QT.DNE -> Just Dne
  QT.EFQ -> Just Efq
  QT.SigmaF -> Just SigmaForm
  QT.SigmaI -> Just SigmaIntro
  QT.SigmaE -> Nothing
  QT.DisjF -> Just DisjForm
  QT.DisjI -> Just DisjIntro
  QT.DisjE -> Just DisjElim
  QT.BotF -> Nothing
  QT.TopF -> Nothing
  QT.TopI -> Just TopIntro
  QT.EnumF -> Just EnumForm
  QT.EnumI -> Just EnumIntro
  QT.EnumE -> Just EnumElim
  QT.IqF -> Just EqForm
  QT.IqI -> Nothing
  QT.IqE -> Nothing
  QT.NatF -> Nothing
  QT.NatI -> Nothing
  QT.NatE -> Nothing

rule :: RuleLabel -> WB.Rule
rule label =
  case label of 
    PiIntro -> piIntro
    PiElim -> piElim
    PiForm -> piForm
    SigmaIntro -> sigmaIntro
    SigmaForm -> sigmaForm
    EqForm -> eqForm
    Membership -> membership
    Dne -> dne
    Efq -> efq
    TopIntro -> topIntro
    AskOracle -> askOracle
    DisjIntro -> disjIntro
    DisjElim -> disjElim
    DisjForm -> disjForm
    EnumForm -> enumForm
    EnumIntro -> enumIntro
    EnumElim -> enumElim

-- | piIntro rule
--
-- +----------+----------------+-------------------------------------------------------------------------------------------+
-- | deduce   | input goal     | \(\Gamma \ \vdash \text{Nothing}:[l] \ (\equiv [[ A1,  ... , An ] -> B])\)                |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | assertion      | \( l \text{ is } \Pi  \text{ type } \)                                                    |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | forwardedTree  | \( [] \)                                                                                  |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | subgoals       | \( [ \text{subgoal1} , \text{subgoal2} ] \)                                               |
-- |          |                +----------------+----------+---------------------------------------------------------------+
-- |          |                |                | goal     | \(\Gamma\vdash\text{Just} ([ A1,..., An ] ->B):[type,kind] \) |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                | subgoal1       | substLst | \( [ ]  \)                                                    |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                |                | clue     | \(([ ],\text{Nothing})\)                                      |
-- |          |                +----------------+----------+---------------------------------------------------------------+
-- |          |                |                | goal     | \( \Gamma , A1, ... , An  \vdash  \text{Nothing} :  [ B ] \)  |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                | subgoal2       | substLst | \( [ ] \)                                                     |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                |                | clue     | \( ([ ],\text{Nothing}) \)                                    |
-- |          +----------------+----------------+----------+---------------------------------------------------------------+
-- |          |   dside        | \[ \Gamma \vdash (\lambda (n). t) : [ [ A1, A2 , ... , An ]  -> B ] \]                    |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          |   subgoalSet1  |  \(\text{"piIntro" Nothing subgoals dside} \)                                             |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | output         | \[ [ \text{subgoalSet1} ] \]                                                              |
-- +----------+----------------+-------------------------------------------------------------------------------------------+
-- | typecheck|input           | \(\Gamma \vdash \text{ Just }t1\ (\equiv \lambda (n). t): [l](\equiv[[ A1,...,An ]->B)]\) |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | assertion      | \( l \text{ is } \Pi \text{ type and } t1 \text{ is } \lambda \text{ type}\)              |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | forwardedTree  | \( [] \)                                                                                  |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | subgoals       | \( [ \text{subgoal1},\text{subgoal2} ] \)                                                 |
-- |          +                +----------------+----------+---------------------------------------------------------------+
-- |          |                | subgoal1       | goal     | \(\Gamma \vdash \text{Just} [A1,..., An] ->B : [type,kind]\)  |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                |                | substLst | \( [] \)                                                      |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                |                | clue     | \( ([],\text{Nothing}) \)                                     |
-- |          |                +----------------+----------+---------------------------------------------------------------+
-- |          |                | subgoal2       | goal     | \(\Gamma , A1, A2, ... , An  \vdash \text{Just} t :  [ B ] \) |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                |                | substLst | \( [] \)                                                      |
-- |          |                |                +----------+---------------------------------------------------------------+
-- |          |                |                | clue     | \( ([],\text{Nothing}) \)                                     |
-- |          +----------------+----------------+----------+---------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash (\lambda (n).t) : head(l)\)                                              |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"piIntro" Nothing subgoals dSide}\)                                              |
-- |          +----------------+-------------------------------------------------------------------------------------------+
-- |          | output         | \([\text{subgoalSet}]\)                                                                   |
-- +----------+----------------+-------------------------------------------------------------------------------------------+
-- pi 型の前件及び型付きラムダ型の型部分は正規化されているものとする
piIntro :: WB.Rule
piIntro goal setting = 
  case WB.acceptableType QT.PiI goal False [] of
  (Nothing,message) -> return ([],message)
  (Just arrowType,_) -> 
    case arrowType of
      A.Arrow l t ->
        let (sig,var) = WB.conFromGoal goal
            subgoalsets = let
                maybeTerm = WB.termFromGoal goal
                canBeConclusionTerm = fmap (lamBody (length l)) maybeTerm
                dSideSubstTerm = ((WB.generatedTempTerm (sig,A.aCon "dummyInDside") (T.pack $ show (length l))))
                dSideterm = maybe (A.betaReduce $ A.addLam (length l) dSideSubstTerm) id maybeTerm
                dSideSubstLst = [WB.SubstSet [] dSideSubstTerm (length l)]
                dSide = A.AJudgment sig var dSideterm arrowType
                subgoal1 = let
                    goal1 = WB.Goal sig (l ++ var) canBeConclusionTerm [t]
                  in WB.SubGoal goal1 [] (M.Nothing,M.Nothing) (M.maybe WB.Inherit (\_ -> WB.OneProof) canBeConclusionTerm)
                subgoal2s = 
                  let subgoalForMem idInLstFromOld = 
                        let
                          goal = 
                            WB.Goal 
                              sig 
                              ((drop ((length l) +1 - idInLstFromOld) (t:l)) ++ var) 
                              (M.Just ((reverse $t:l) !! idInLstFromOld))
                              [A.aType,A.Conclusion DdB.Kind]
                        in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                  in map subgoalForMem [0..(length l - 1)]
              in [WB.SubGoalSet QT.PiI M.Nothing (subgoal1:subgoal2s) (dSide,dSideSubstLst)]
        in return (subgoalsets,"")
      _ -> return ([],WB.exitMessage (WB.TypeMisMatch arrowType) QT.PiI)

-- | The body under `num` binders, eta-expanding a term with fewer lambdas: the
-- node keeps the given term, so a body searched without one lets any term through.
lamBody :: Int -> A.Arrowterm -> A.Arrowterm
lamBody 0 term = term
lamBody num (A.ArrowLam body) = lamBody (num - 1) body
lamBody num term = lamBody (num - 1) (A.ArrowApp (A.shiftIndices term 1 0) (A.aVar 0))

-- | topIntro
topIntro :: WB.Rule
topIntro goal setting = 
  case WB.acceptableType QT.TopI goal True [(A.ArrowEnum (A.EnumLabel "top") [(A.Const "unit")])] of
  (Nothing,message) -> return ([],message)
  (Just _,_) -> 
    let (sig,var) = WB.conFromGoal goal
        subgoalset = return ([WB.SubGoalSet QT.TopI M.Nothing [] (A.AJudgment sig var (A.Conclusion DdB.Unit) (A.ArrowEnum (A.EnumLabel "top") [(A.Const "unit")]), [])],"")
    in M.maybe (subgoalset) (\term -> if term == (A.Conclusion DdB.Unit) then subgoalset else return ([],WB.exitMessage (WB.TermMisMatch (M.Just term)) QT.TopI)) (WB.termFromGoal goal)


-- | piElim rule
--
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | deduce   | input goal     | \(\Gamma \ \vdash \text{Nothing}:[l] \ (\equiv [love(x,y)])\)                                                    |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( len(l)=1 \text{ and } head (l) \not \equiv kind \)                                                            |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | forwardTrees   | \( [tree1, tree2, tree3 ] \)                                                                                     |
-- |          |                +-------+----------------------------------------------------------------------------------------------------------+
-- |          |                | tree1 | \( \text{tree of } \Gamma \vdash_F f1 : [u1 : Ha1 , ... , un : Han] -> love(u1,un) \)                    |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoal1      | goal    | \( \Gamma \vdash \text{Nothing} : [ Ha1 ]  \)                                  |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ( [], \text{Just} (love(var(-1),var(-n)),love(x,y))) \)                     |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoal2      | goal    | \( \Gamma \vdash \text{Nothing} : [ Ha2 ]   \)                                 |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ([], \text{Nothing}) \)                                                     |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoaln      | goal    | \( \Gamma \vdash \text{Nothing} : [ Han ]  \)                                  |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ( [], \text{Just} (love(var(n-2) , var(-1)) ,love(x,y)) ) \)                |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | dSide         | \(\Gamma  \vdash f1 [var(-1),var(-2),...,var(-n)] : love(x,y)  \)                        |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoalSet1   | \( \text{"piElim" (Just tree1) subgoals dside} \)                                        |
-- |          |                +-------+---------------+------------------------------------------------------------------------------------------+
-- |          |                | tree2 | \( \text{tree of } \Gamma \vdash_F f2 : [u1 : Hb1 , ... , um : Hbm] -> u2(x,u1) \)                       |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoal1      | goal    | \( \Gamma \vdash \text{Nothing} : [ Hb1 ]  \)                                  |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ( [], \text{Just} (var(-2)(x, var(-1)),love(x,y))) \)                       |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoal2      | goal    | \( \Gamma \vdash \text{Nothing} : [ Hb2 ]   \)                                 |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ([], \text{Just} (var(-1) (x, var(0)),love(x,y))) \)                        |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoalm      | goal    | \( \Gamma \vdash \text{Nothing} : [ Hbm ]  \)                                  |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ( [], \text{Just} (love(var(n-2) , var(-1)) ,love(x,y)) ) \)                |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | dSide         | \(\Gamma  \vdash f2 [var(-1),var(-2),...,var(-n)] : love(x,y)  \)                        |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoalSet1   | \( \text{"piElim" (Just tree2) subgoals dside} \)                                        |
-- |          |                +-------+---------------+------------------------------------------------------------------------------------------+
-- |          |                | tree3 | \( \text{tree of } \Gamma \vdash_F f3 : [u1 : Hc1 , ... , ul : u2(u1)] -> love(u1,y) \)                  |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoal1      | goal    | \( \Gamma \vdash \text{Nothing} : [ Hc1 ]  \)                                  |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ( [(var(-2)(var(-1)),var(-l))], \text{Just} (love(var -1,y), love(x,y))) \) |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoal2      | goal    | \( \Gamma \vdash \text{Nothing} : [ Hc2 ]   \)                                 |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [] \)                                                                       |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ([(var(-1)(var(0)), var(-(l-1)))], \text{Nothing} \)                        |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoall      | goal    | \( \Gamma \vdash \text{Nothing} : [ u2(u1) ]  \)                               |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | substLst| \( [([], var(-1)), ([], var (-2))] \)                                          |
-- |          |                |       |               +---------+--------------------------------------------------------------------------------+
-- |          |                |       |               | clue    | \( ( [], \text{Nothing}  ) \)                                                  |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | dSide         | \(\Gamma  \vdash f3 [var(-1),var(-2),...,var(-n)] : love(x,y)  \)                        |
-- |          |                |       +---------------+---------+--------------------------------------------------------------------------------+
-- |          |                |       | subgoalSet1   | \( \text{"piElim" (Just tree3) subgoals dside} \)                                        |
-- |          +----------------+-------+----------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [ subgoalSet1, subgoalSet2, subgoalSet3 ] \)                                                                  |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \( \Gamma \vdash t( \equiv Just f1 [h1, h2, ... , x, ... , hn]) : [l] \ (\equiv [[ A1,  ... , An ] -> B])\)      |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( len(l)=1 \text{ and } head (l) \not \equiv kind \text{ and } t \text{ is Just App type}\)                     |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | tree           | \( \text{tree of } \Gamma \vdash f1 : [ H1, H2, ... , Hm, ... , Hn] -> a (\equiv love(var (n-m),y) \)            |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( a [h1/ var(n-1)][h2/var(n-2)]...[x/var(n-m)]...[hn/var(0)] \equiv love(x,y) \)                                |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | subgoals       | subgoal1  | goal   | \( \Gamma \vdash \text{Just} h1 : [H1] \)                                                   |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoal2  | goal   | \( \Gamma \vdash \text{Just} h1 : [H2] \)                                                   |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoalm  | goal   | \( \Gamma \vdash \text{Just} h1 : [Hm] \)                                                   |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoaln  | goal   | \( \Gamma \vdash \text{Just} h1 : [Hn] \)                                                   |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash f1 [h1, h2, ... , x, ... , hn] : love(x,y) \)                                                   |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"piElim" (Just tree1) subgoals dside} \)                                                                |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- pi 型の前件及び型付きラムダ型の型部分は正規化されているものとする
piElim :: WB.Rule
piElim goal setting =
  case WB.acceptableType QT.PiE goal False [(A.Conclusion DdB.Kind)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      let (sig,var) = WB.conFromGoal goal
          maybeTerm = WB.termFromGoal goal
          normalizedTerm = fmap (DdB.betaReduce . A.arrow2DT) maybeTerm
          termsInProofTerm = maybe [] A.termsInAppTerm maybeTerm
          termIsNotAppType = (length termsInProofTerm == 1) -- When termsInProofTerm is a list with one element, the term is not appType
          isDeduce = null termsInProofTerm
          (env',b') = case arrowType of A.Arrow env b -> (env,b) ; _ -> ([],arrowType)
          -- if typecheck, the arguments of the function specified in the term. Forwarding
          -- can make the function compound (λx.π1(f x), (eqElim t)); its application is
          -- then beta-reduced in the term, so match it instead of reading off the spine.
          argsInTerm d canBeFunctionTerm
            | isDeduce = M.Just []
            | not termIsNotAppType && (length termsInProofTerm) == (d+1) && canBeFunctionTerm == last termsInProofTerm =
                M.Just (reverse $ init termsInProofTerm)
            | d >= 1 = normalizedTerm >>= argsOfReducedApp d canBeFunctionTerm
            | otherwise = M.Nothing
      in
          let
            argNumAndFunctions = -- return [(the num of args,functionTree,args in the term)]
              let forwarded = F.forwardContext (WB.enableEq setting) sig var
                  argNumAndFunction functionTree = -- return Maybe (the num of args,functionTree) pair "the num of args" is the num `function` need to gain `r`
                    let canBeFunctionJudgment = A.downSide' functionTree
                        canBeFunctionTerm = A.termfromAJudgment canBeFunctionJudgment
                    in
                      case A.typefromAJudgment canBeFunctionJudgment of
                        A.Arrow env b -> 
                          let d = (length env) - (length env')
                              argTerms = argsInTerm d canBeFunctionTerm
                          in 
                            if  -- checkif deduce or Typecheck
                              M.isJust argTerms
                              && -- If target is Arrow type such as A->B, we can use only functions with more arguments than arrowType such as C->A->B which has 2 args.
                              d >= 0
                              && -- exclude A -> C for proofsearch about B
                              A.canBeSame d (A.betaReduce $ A.arrowNotat $ A.Arrow (take (length env') env) b) (A.betaReduce $ A.arrowNotat $ A.shiftIndices (A.Arrow env' b') d 0)
                            then M.Just (d,functionTree,M.fromMaybe [] argTerms) 
                            else M.Nothing
                        _ -> M.Nothing
              in
                M.mapMaybe argNumAndFunction (WB.trees forwarded)
            subgoalsetForFunctionsIO =
              let subgoalsetForFunction (argNum,functionTree,argTerms) = 
                    let functionJudgment = A.downSide' functionTree
                        A.Arrow args result = -- format the function ; if the (function,result) is ([a,b]->c,b->c), the term will be ([a]->([b]->c))
                              let A.Arrow formerLst latter = A.typefromAJudgment functionJudgment
                                  notArgFormerNum = length formerLst - argNum
                              in A.Arrow (drop notArgFormerNum formerLst) (A.arrowNotat $ A.Arrow (take notArgFormerNum formerLst) latter)  
                        dSideSet =
                          let
                            dSideSubstLst' = map (\num -> WB.SubstSet [] (WB.generatedTempTerm (sig,arrowType) (T.pack $ show num)) num) [0..(argNum-1)]
                            arrowTerm = M.maybe (A.betaReduce $ foldl A.ArrowApp (A.termfromAJudgment functionJudgment) (reverse $ map (\(WB.SubstSet _ term _) -> term)  dSideSubstLst')) id maybeTerm
                            arrowType' = A.shiftIndices (foldl (\r (old,new) -> A.arrowSubst r new old) result (map (\(WB.SubstSet _ term num) -> (A.aVar num,term)) dSideSubstLst')) (negate argNum) argNum
                          in (A.AJudgment sig var arrowTerm arrowType',dSideSubstLst')
                        subgoals =
                          let
                            parentLsts = -- ex : [(4,[1,3]),(3,[1,3]),(2,[]),(1,[0,1]),(0,[])] for [ y0:entity, y1:var 1(var 0),y2:entity ->type,y3:var3(var 1)] => var 1(var 3) 
                              reverse $ zipWith (\term num -> (num,A.varsInaTerm term)) (reverse (result:args)) [0..]
                            subgoalForArg idInLstFromOld = 
                              let origin = (reverse args) !! idInLstFromOld
                                  parentLst' = M.maybe [] (\parentIds -> filter (< idInLstFromOld) $ L.sort parentIds) (lookup idInLstFromOld parentLsts)
                                  substLst = map (\num -> (WB.SubstSet [] (WB.generatedTempTerm (sig,origin) (T.pack $ show num)) num)) $ filter (0<=) parentLst'
                                  targetArg = A.shiftIndices (foldl (\target (WB.SubstSet lst term num) -> A.arrowSubst target term (A.aVar num)) origin substLst) (-idInLstFromOld) 0
                                  goal' = WB.Goal sig var (if isDeduce then M.Nothing else (M.Just $ argTerms !! idInLstFromOld)) [targetArg]
                                  tempTerm = WB.generatedTempTerm (sig,result) (T.pack $ show $ WB.generatedTempTerm (sig,arrowType) "temp")
                                  substedPerElement = 
                                    M.mapMaybe
                                      (\(argIdFromOld,parentLst) -> 
                                        if any (==argIdFromOld-idInLstFromOld-1) parentLst && (argIdFromOld <= argNum)
                                          then M.Just $ (argIdFromOld,WB.substedTempterm tempTerm ((reverse $result:args) !! argIdFromOld,argIdFromOld) idInLstFromOld)
                                          else M.Nothing
                                      )
                                      parentLsts
                                  clueWithArgs = M.Just (tempTerm,(filter (\(id,_) -> id < argNum) substedPerElement))
                                  clueWithResult = 
                                    maybe 
                                      M.Nothing 
                                      (\result' -> 
                                        let clueLst = L.nub $ filter ((tempTerm ==) .fst) $(map (\(fst_,snd_) -> (A.betaReduce $ A.arrowNotat fst_,A.betaReduce $ A.arrowNotat snd_) )$ A.canBeSame' 0 result' arrowType)
                                        in if length clueLst == 1 then M.Just (snd $ head clueLst) else M.Nothing) 
                                      (lookup argNum substedPerElement)
                                in WB.SubGoal goal' (L.nub substLst) (clueWithArgs,clueWithResult) (if isDeduce then WB.AllProof else WB.OneProof)
                          in map subgoalForArg [0..(argNum-1)] 
                    in return (WB.SubGoalSet QT.PiE (M.Just functionTree) subgoals dSideSet)
              in sequence $ map subgoalsetForFunction argNumAndFunctions
      in if termIsNotAppType && null argNumAndFunctions -- point2 : termMisMatch
        then return ([],WB.exitMessage (WB.TermMisMatch maybeTerm) QT.PiE)
        else subgoalsetForFunctionsIO >>= \subgoalsetForFunctions -> return (subgoalsetForFunctions,"")

-- | The arguments a1..an such that `function a1 .. an`, beta-reduced, is `term`
-- (beta-normal).
-- The function's leading lambdas become holes matched against `term`; any further
-- arguments are peeled off the outside of `term`.
argsOfReducedApp :: Int -> A.Arrowterm -> DdB.Preterm -> M.Maybe [A.Arrowterm]
argsOfReducedApp argNum function term = do
  let (lamNum,body) = stripLams argNum (DdB.betaReduce $ A.arrow2DT function)
  (core,outerArgs) <- peelApps (argNum - lamNum) term
  holes <- matchReduced lamNum 0 body core []
  innerArgs <- mapM (`lookup` holes) [lamNum-1, lamNum-2 .. 0]
  return $ map A.fromDT2A (innerArgs ++ outerArgs)
  where
    stripLams n (DdB.Lam m) | n > 0 = let (k,b) = stripLams (n-1) m in (k+1,b)
    stripLams _ t = (0,t)
    peelApps 0 t = M.Just (t,[])
    peelApps n (DdB.App m a) = (\(c,as) -> (c,as ++ [a])) <$> peelApps (n-1) m
    peelApps _ _ = M.Nothing

-- | Matches `pattern`, under `depth` binders of its own, against `term`. Variables
-- depth..depth+holeNum-1 of the pattern are holes, recorded by hole number.
matchReduced :: Int -> Int -> DdB.Preterm -> DdB.Preterm -> [(Int,DdB.Preterm)] -> M.Maybe [(Int,DdB.Preterm)]
matchReduced holeNum depth pattern term holes = case pattern of
  DdB.Var i
    | i < depth -> if term == DdB.Var i then M.Just holes else M.Nothing
    | i < depth + holeNum ->
        if hasFreeBelow depth 0 term
          then M.Nothing  -- the hole would capture a variable bound inside the pattern
          else
            let filler = DdB.shiftIndices term (negate depth) 0
            in case lookup (i - depth) holes of
                 M.Nothing -> M.Just ((i - depth,filler) : holes)
                 M.Just prev -> if prev == filler then M.Just holes else M.Nothing
    | otherwise -> if term == DdB.Var (i - holeNum) then M.Just holes else M.Nothing
  _ ->
    let (patternTag,patternKids) = termShape pattern
        (termTag,termKids) = termShape term
    in if patternTag /= termTag || length patternKids /= length termKids
         then M.Nothing
         else CM.foldM (\hs ((bound,p),(_,t)) -> matchReduced holeNum (depth + bound) p t hs) holes (zip patternKids termKids)

-- | Whether `term`, under `depth` binders of its own, mentions a free variable below `n`.
hasFreeBelow :: Int -> Int -> DdB.Preterm -> Bool
hasFreeBelow n depth term = case term of
  DdB.Var i -> i >= depth && i - depth < n
  _ -> any (\(bound,kid) -> hasFreeBelow n (depth + bound) kid) (snd $ termShape term)

-- | A constructor tag and the subterms, each with the number of binders it is under.
termShape :: DdB.Preterm -> (String,[(Int,DdB.Preterm)])
termShape term = case term of
  DdB.Var i -> ("Var " ++ show i,[])
  DdB.Con c -> ("Con " ++ T.unpack c,[])
  DdB.Type -> ("Type",[])
  DdB.Kind -> ("Kind",[])
  DdB.Pi a b -> ("Pi",[(0,a),(1,b)])
  DdB.Lam m -> ("Lam",[(1,m)])
  DdB.App m n -> ("App",[(0,m),(0,n)])
  DdB.Not m -> ("Not",[(0,m)])
  DdB.Sigma a b -> ("Sigma",[(0,a),(1,b)])
  DdB.Pair m n -> ("Pair",[(0,m),(0,n)])
  DdB.Proj s m -> ("Proj " ++ show s,[(0,m)])
  DdB.Disj a b -> ("Disj",[(0,a),(0,b)])
  DdB.Iota s m -> ("Iota " ++ show s,[(0,m)])
  DdB.Unpack p l m n -> ("Unpack",[(0,p),(0,l),(0,m),(0,n)])
  DdB.Bot -> ("Bot",[])
  DdB.Unit -> ("Unit",[])
  DdB.Top -> ("Top",[])
  DdB.Entity -> ("Entity",[])
  DdB.Nat -> ("Nat",[])
  DdB.Zero -> ("Zero",[])
  DdB.Succ n -> ("Succ",[(0,n)])
  DdB.Natrec p n e f -> ("Natrec",[(0,p),(0,n),(0,e),(0,f)])
  DdB.Eq a m n -> ("Eq",[(0,a),(0,m),(0,n)])
  DdB.Refl a m -> ("Refl",[(0,a),(0,m)])
  DdB.Idpeel p e r -> ("Idpeel",[(0,p),(0,e),(0,r)])

-- | piForm
-- 
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \( \Gamma \vdash  t (\equiv \text{Just } [ A1, man(var (0)) , ... , An ]  -> B) : [ s ] \)                       |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( t \text{ is Just } \Pi \text{ type and (members of s are only type or kind) } \)                              |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | subgoals       | subgoal1  | goal   | \( \Gamma \vdash \text{Just } A1 : [type,kind] \)                                           |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoal2  | goal   | \( \Gamma , A1 \vdash \text{Just} man(var 0) :  [ type , kind ]  \)                         |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoaln  | goal   | \( \Gamma  , A1, man (var(0)), ...  \vdash \text{Just } An : [type,kind] \)                 |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoalB  | goal   | \( \Gamma , A1, man (var(0)), ... , An \vdash \text{Just } B : [s] \)                       |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash [A1,man(var(0)),...,An] -> B  : s \)                                                            |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"piForm" (Nothing) [subgoal] dside} \)                                                                  |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
piForm :: WB.Rule
piForm goal setting = 
  case WB.acceptableType QT.PiF goal True [(A.Conclusion DdB.Type),(A.Conclusion DdB.Kind)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      case WB.termFromGoal goal of
        M.Just (A.Arrow con res) ->
          let (sig,var) = WB.conFromGoal goal
              subgoalset = 
                let dside = A.AJudgment sig var (A.Arrow con res) arrowType
                    subgoals = 
                      let subgoalForMem idInLstFromOld = 
                            let
                              goal = 
                                WB.Goal 
                                  sig 
                                  ((drop ((length con) +1 - idInLstFromOld) (res:con)) ++ var) 
                                  (M.Just ((reverse $res:con) !! idInLstFromOld))
                                  (if idInLstFromOld == 0 then [arrowType] else [A.aType,A.Conclusion DdB.Kind])
                            in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                      in map subgoalForMem [0..(length con)]
                in WB.SubGoalSet QT.PiF M.Nothing subgoals (dside,[])
          in return ([subgoalset],"")
        term ->  -- if term is M.Nothing or M.Just `not Arrow type`, return WB.TermMisMatch
          return ([],WB.exitMessage (WB.TermMisMatch term) QT.PiF)


-- | sigmaIntro
-- 
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | deduce   | input goal     | \(\Gamma \ \vdash \text{Nothing}:[l] \ (\equiv [ \Sigma ([A1, man(var 0),...,An],B)])\)                          |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( len(l)=1  \)                                                                                                  |
-- |          +----------------+-------------+----------+-----------------------------------------------------------------------------------------+
-- |          | subgoals       |  subgoal1   |goal      | \( \Gamma \vdash \text{Nothing }: [A1 ]\)                                               |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [] \)                                                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([ (var -2, (man (var -1))) ] ,\text{Nothing})\)                                     |
-- |          |                +-------------+----------+-----------------------------------------------------------------------------------------+
-- |          |                | subgoal2    | goal     | \( \Gamma , A1 \vdash \text{Nothing } : [man (var (0))]\)                               |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [([],var(-1))] \)                                                                    |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([  ] ,\text{Nothing})\)                                                             |
-- |          |                +-------------+----------+-----------------------------------------------------------------------------------------+
-- |          |                | subgoaln    | goal     | \( \Gamma , A1 ,man (var(0)) ... \vdash \text{Nothing } : [An]\)                        |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [] \)                                                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([  ] ,\text{Nothing})\)                                                             |
-- |          |                +-------------+----------+-----------------------------------------------------------------------------------------+
-- |          |                | subgoalB    | goal     | \( \Gamma , A1 ,man(var(0)), ... , An \vdash \text{Nothing } : [B]\)                    |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [] \)                                                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([  ] ,\text{Nothing})\)                                                             |
-- |          +----------------+-------------+----------+-----------------------------------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash (var -2, ( var -3, (...,( var -(n-1) ,var -n)...))) : \Sigma [A1,man(var(0)),...,An] ,B \)      |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"sigmaIntro" Nothing subgoals dSide} \)                                                                 |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \(\Gamma \vdash t (\equiv Just (h1,(h2,(...,(hn,hb))))) :[l] \ (\equiv [ \Sigma ([A1, man(var 0),...,An],B)])\)  |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \(  \text{len}(l)=1 \text{ and t is Just pair type} \)                                                           |
-- |          +----------------+-------------+----------+-----------------------------------------------------------------------------------------+
-- |          | subgoals       |  subgoal1   |goal      | \( \Gamma \vdash \text{Just} h1 : [A1]\)                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [] \)                                                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([ (var -2, (man (var -1))) ] ,\text{Nothing})\)                                     |
-- |          |                +-------------+----------+-----------------------------------------------------------------------------------------+
-- |          |                | subgoal2    | goal     | \( \Gamma, A1 \vdash \text{Just} h2: [man(var 0)]\)                                     |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [([],var(-1))] \)                                                                    |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([  ] ,\text{Nothing})\)                                                             |
-- |          |                +-------------+----------+-----------------------------------------------------------------------------------------+
-- |          |                | subgoaln    | goal     | \( \Gamma, A1, man(var 0) ... \vdash \text{Just} hn : [An]\)                            |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [] \)                                                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([  ] ,\text{Nothing})\)                                                             |
-- |          |                +-------------+----------+-----------------------------------------------------------------------------------------+
-- |          |                | subgoalB    | goal     | \( \Gamma, A1, man(var 0) ... An \vdash \text{Just} hb : [B]\)                          |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | substLst | \( [] \)                                                                                |
-- |          |                |             +----------+-----------------------------------------------------------------------------------------+
-- |          |                |             | clue     | \( ([  ] ,\text{Nothing})\)                                                             |
-- |          +----------------+-------------+----------+-----------------------------------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash (var -2, ( var -3, (...,( var -(n-1) ,var -n)...))) : \Sigma [A1,man(var(0)),...,An] ,B \)      |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"sigmaIntro" Nothing subgoals dSide} \)                                                                 |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+

sigmaIntro :: WB.Rule
-- targetSigma = A.ArrowSigma' [A.Arrow [A.aCon $ T.pack "A"] (A.ArrowApp (A.aCon $ T.pack "B") (A.aVar 0))] (A.Arrow [A.aCon $ T.pack "A"] (A.ArrowApp (A.ArrowApp (A.aCon $ T.pack "C") (A.aVar 0)) (A.ArrowApp (A.aVar 1) (A.aVar 0)))) 
-- について、shiftIndices term -1 0 が A -> C 0 0 0 になっちゃう問題。shiftIndices  -1 を使うのが向いていない説がある。
sigmaIntro goal setting = 
  case WB.acceptableType QT.SigmaI goal False [] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just (A.ArrowSigma' for0 lat0),_) ->
      let (sig,var) = WB.conFromGoal goal
          maybeTerm = WB.termFromGoal goal
          (for,lat) = maybe (for0,lat0) (regroupSigma for0 lat0) maybeTerm
          termsInProofTerm = maybe [] (pairMembers (length for + 1)) maybeTerm
          -- A projection of nested Σ type may be forwarded only in parts,
          -- so membership cannot always take it whole.
          termIsNotPairType = case maybeTerm of
            M.Just (A.ArrowPair _ _) -> False
            M.Just (A.ArrowProj _ _) -> False
            M.Just _ -> True
            M.Nothing -> False
          isDeduce = null termsInProofTerm
      in if termIsNotPairType -- point2 : termMisMatch
        then return ([],WB.exitMessage (WB.TermMisMatch maybeTerm) QT.SigmaI)
        else
          let subgoalset =  let 
                (dSide,dSideSubstLst) = let
                  memNum = length $ lat:for
                  substTerm varId = WB.generatedTempTerm (sig,A.aCon "dummyInSigmaIntro") (T.pack $ show varId)
                  substLst = map (\num -> WB.SubstSet [] (substTerm num) num) [0..memNum-1]
                  arrowTerm = maybe (foldr A.ArrowPair (substTerm 0) (map substTerm (reverse [1..(memNum-1)]))) id maybeTerm
                  in (A.AJudgment sig var arrowTerm (A.ArrowSigma' for lat),substLst)
                subgoals =
                  let parentLsts = -- ex : [(4,[1,3]),(3,[1,3]),(2,[]),(1,[0,1]),(0,[])] for [ y0:entity, y1:var 1(var 0),y2:entity ->type,y3:var3(var 1),var 1(var 3)] 
                          reverse $ zipWith (\term num -> (num,A.varsInaTerm term)) (reverse (lat:for)) [0..]
                      subgoalForMem idInLstFromOld = 
                        let origin = (reverse $ lat:for) !! idInLstFromOld
                            parentLst' = M.maybe [] (\parentIds -> filter (\num -> 0 <= num && num < idInLstFromOld) $ L.sort parentIds) (lookup idInLstFromOld parentLsts)
                            substLst = map (\num ->  (WB.SubstSet [] (WB.generatedTempTerm (sig,origin) (T.pack $ show (idInLstFromOld-1-num))) num)) parentLst'
                            targetMem = A.shiftIndices (foldl (\target (WB.SubstSet lst term num) -> A.arrowSubst target term (A.aVar num)) origin substLst) (-idInLstFromOld) 0
                            goal' = WB.Goal sig var (if isDeduce then M.Nothing else M.Just$ termsInProofTerm !! idInLstFromOld) [targetMem]
                            clues = 
                              let tempTerm = WB.generatedTempTerm (sig,lat) "temp"
                              in M.Just (tempTerm,M.mapMaybe 
                                  (\(argIdFromOld,parentLst) -> 
                                    if any (==argIdFromOld-idInLstFromOld-1) parentLst 
                                      then M.Just $ (argIdFromOld,WB.substedTempterm tempTerm ((reverse $lat:for) !! argIdFromOld,argIdFromOld) idInLstFromOld)
                                      else M.Nothing) parentLsts
                              )
                        in WB.SubGoal goal' substLst (clues,M.Nothing) (if isDeduce then (if idInLstFromOld == length for then WB.Inherit else WB.AllProof) else WB.OneProof)
                  in map subgoalForMem [0..(length for)]
                in WB.SubGoalSet QT.SigmaI M.Nothing subgoals (dSide,dSideSubstLst)
            in return ([subgoalset],"")
    (Just a,message) -> -- point3 : typeMisMatch
      return ([],WB.exitMessage (WB.TypeMisMatch a) QT.SigmaI)

-- | Exactly `num` members, split by projections where the pair is shorter: the
-- node keeps the given term, so an unchecked extra member would let it through.
pairMembers :: Int -> A.Arrowterm -> [A.Arrowterm]
pairMembers 1 term = [term]
pairMembers num (A.ArrowPair f t) = f : pairMembers (num - 1) t
pairMembers num term = A.ArrowProj A.ArrowFst term : pairMembers (num - 1) (A.ArrowProj A.ArrowSnd term)

-- | When the pair ends early, its last member proves the rest of the Σ whole:
-- projections of some terms (e.g. a case) have no rule.
regroupSigma :: [A.Arrowterm] -> A.Arrowterm -> A.Arrowterm -> ([A.Arrowterm],A.Arrowterm)
regroupSigma for lat term =
  let given = pairCount term + 1
      folded = length for + 1 - given
  in if given > 1 && folded > 0
       then (drop folded for, A.ArrowSigma' (take folded for) lat)
       else (for,lat)
  where
    pairCount (A.ArrowPair _ t) = 1 + pairCount t
    pairCount _ = 0


-- | sigmaForm
-- 
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \( \Gamma \vdash  t (\equiv \text{Just } \Sigma ([ A1, man(var 0) , ... , An ], B))) : s \)                      |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( t \text{ is Just } \Sigma \text{ type and (s is a list contains type) } \)                                    |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | subgoals       | subgoal1  | goal   | \( \Gamma \vdash \text{Just } A1 : [type,kind] \)                                           |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( (([(var -2 , (man (var -1)))],\text{Nothing})) \)                                        |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoal2  | goal   | \( \Gamma , A1 \vdash \text{Just} man(var (0)) :  [ type , kind ]  \)                       |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [([],var(-1))] \)                                                                        |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoaln  | goal   | \( \Gamma  , A1, man (var(0)), ...  \vdash \text{Just } An : [type,kind] \)                 |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoalB  | goal   | \( \Gamma , A1, man (var(0)), ... , An \vdash \text{Just } B : [\text{type}] \)             |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash \Sigma [A1,man(var(0)),...,An] -> B  : type \)                                                  |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"sigmaForm" (Nothing) subgoals dSide} \)                                                                |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
sigmaForm :: WB.Rule

sigmaForm goal setting = 
  case WB.acceptableType QT.SigmaF goal True [(A.Conclusion DdB.Type)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) ->
      case WB.termFromGoal goal of
        M.Just (A.ArrowSigma' con res) -> 
          let (sig,var) = WB.conFromGoal goal
              subgoalset = 
                let dside = A.AJudgment sig var (A.ArrowSigma' con res) arrowType
                    subgoals = 
                      let subgoalForMem idInLstFromOld = 
                            let 
                              goal = 
                                WB.Goal 
                                  sig 
                                  ((drop ((length con) - idInLstFromOld) con) ++ var) 
                                  (M.Just ((reverse con) !! idInLstFromOld))
                                  [A.aType,A.Conclusion DdB.Kind]
                            in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                      in (WB.SubGoal ( WB.Goal sig (con ++ var) (M.Just res) [A.aType]) [] (M.Nothing,M.Nothing) WB.OneProof):map subgoalForMem [0..((length con)-1)]
                in WB.SubGoalSet QT.SigmaF M.Nothing subgoals (dside,[])
          in return ([subgoalset],"")
        term -> -- if term is M.Nothing or M.Just `not Arrow type`, return WB.TermMisMatch
          return ([],WB.exitMessage (WB.TermMisMatch term) QT.SigmaF)

-- | eqForm
-- 
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \( \Gamma \vdash  t (\equiv \text{Just } A {=}_{c} B : s \)                                                      |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( t \text{ is Just } = \text{ type and (s is a list contains type) } \)                                         |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | subgoals       | subgoal1  | goal   | \( \Gamma \vdash \text{Just } c : [type] \)                                                 |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoal2  | goal   | \( \Gamma \vdash \text{Just} A : [ c ] \)                                                   |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          |                +-----------+--------+---------------------------------------------------------------------------------------------+
-- |          |                | subgoaln  | goal   | \( \Gamma \vdash \text{Just } B : [ c ] \)                                                  |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           |substLst| \( [] \)                                                                                    |
-- |          |                |           +--------+---------------------------------------------------------------------------------------------+
-- |          |                |           | clue   | \( ([],\text{Nothing}) \)                                                                   |
-- |          +----------------+-----------+--------+---------------------------------------------------------------------------------------------+
-- |          | dSide          | \( \Gamma \vdash t (\equiv \text{Just } A {=}_{c} B : s \)                                                       |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"eqForm" (Nothing) subgoals dSide} \)                                                                   |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
eqForm :: WB.Rule
eqForm goal setting= 
  case WB.acceptableType QT.IqF goal True [(A.Conclusion DdB.Type),(A.Conclusion DdB.Kind)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      case (WB.termFromGoal goal,WB.enableEq setting) of
        (M.Just (A.ArrowEq t a b),True) ->
          let (sig,var) = WB.conFromGoal goal
              subgoalset = 
                let dside = A.AJudgment sig var (A.ArrowEq t a b) arrowType
                    subgoalForT =
                      let goal = WB.Goal sig var (M.Just t) [arrowType]
                      in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                    subgoalForA =
                      let goal = WB.Goal sig var (M.Just a) [t]
                      in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                    subgoalForB =
                      let goal = WB.Goal sig var (M.Just b) [t]
                      in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                in WB.SubGoalSet QT.IqF M.Nothing [subgoalForT,subgoalForA,subgoalForB] (dside,[])
          in return ([subgoalset],"")
        (term,_) -> -- if term is M.Nothing or M.Just `not Arrow type`, return WB.TermMisMatch
          return ([],WB.exitMessage (WB.TermMisMatch term) QT.IqF)

-- | membership
-- 
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | deduce   | input goal     | \( \Gamma \vdash  \text{Nothing} : l \)                                                                          |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( l \equiv [H] \)                                                                                               |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | forwardedTree  | \( [tree1,tree2,...,treen] \)                                                                                    |
-- |          |                +-----------+------------------------------------------------------------------------------------------------------+
-- |          |                | tree1     | \( \text{tree of} \Gamma \vdash h1 : H\)                                                             |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | subgoals  | \( [] \)                                                                                 |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | dSide     | \( \Gamma \vdash h1 : H \)                                                               |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           |subgoalSet | \( \text{ "membership" tree1 [ ] dside } \)                                              |
-- |          |                +-----------+-----------+------------------------------------------------------------------------------------------+
-- |          |                | tree2     | \( \text{tree of } \Gamma \vdash h2 : H\)                                                            |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | subgoals  | \( [] \)                                                                                 |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | dSide     | \( \Gamma \vdash h2 : H \)                                                               |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           |subgoalSet | \( \text{ "membership" tree2 [ ] dside } \)                                              |
-- |          +----------------+-----------+-----------+------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet1,subgoalSet2,...,subgoalSetn] \)                                                                  |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \( \Gamma \vdash  \text{Just} t : l \)                                                                           |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( l \equiv [H] \)                                                                                               |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | forwardedTree  | \( [tree1,tree2,...,treen] \)                                                                                    |
-- |          |                +-----------+------------------------------------------------------------------------------------------------------+
-- |          |                | tree1     | \( \text{tree of } \Gamma \vdash h1 : H\)                                                            |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | assertion | \( h1 \equiv t\)                                                                         |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | subgoals  | \( [] \)                                                                                 |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | dSide     | \( \Gamma \vdash h1 : H \)                                                               |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           |subgoalSet | \( \text{ "membership" tree1 [ ] dside } \)                                              |
-- |          |                +-----------+-----------+------------------------------------------------------------------------------------------+
-- |          |                | tree2     | \( \text{tree of} \Gamma \vdash h2 : H\)                                                             |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | assertion | \( h2 \equiv t \)                                                                        |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | subgoals  | \( [] \)                                                                                 |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           | dSide     | \( \Gamma \vdash h2 : H \)                                                               |
-- |          |                |           +-----------+------------------------------------------------------------------------------------------+
-- |          |                |           |subgoalSet | \( \text{ "membership" tree2 [ ] dside } \)                                              |
-- |          +----------------+-----------+-----------+------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet1,subgoalSet2,...,subgoalSetn] \)                                                                  |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
membership :: WB.Rule
membership goal setting = 
  case WB.acceptableType QT.Var goal False [] of
    (Nothing,message) -> return ([],message)
    (Just arrowType,_) -> 
      let (sig,var) = WB.conFromGoal goal
          forwardedTrees = WB.trees $ F.forwardContext (WB.enableEq setting) sig var
          trees = L.nub $
            filter 
              (\tree ->
                  let
                    x = A.downSide' tree
                    xCon = A.envfromAJudgment x
                    xType = A.typefromAJudgment x
                    xTerm = A.termfromAJudgment x
                    aboutTerm = maybe True (\term -> A.sameTerm ((sig,var),term) (xCon,xTerm)) (WB.termFromGoal goal)
                  in
                    aboutTerm && A.sameTerm ((sig,var),arrowType) (xCon,xType))
              forwardedTrees
          subgoalsets =
            map
              (\tree ->
                let
                  dSide = A.downSide' tree
                in WB.SubGoalSet QT.Var (M.Just tree) [] (dSide,[])
              )
              trees
      in return (subgoalsets,"")

askOracle :: WB.Rule
askOracle goal setting =
  maybe 
    (return ([],"oracle Disabled")) 
    (\ oracleFun ->
            case WB.acceptableType QT.Con goal False [] of
        (Just appTerm,_) -> 
          let (sig,var) = WB.conFromGoal goal
              unsnoc lst = case lst of [] -> M.Nothing; lst' -> M.Just (init lst', last lst') 
              disassemble t = maybe ([],A.aType) id (unsnoc $ A.termsInAppTerm t)  -- If `term` is not an AppTerm, we fall back to a dummy `( [], aType )`. This dummy value is safe because the empty `targetLst` is immediately rejected by the `null targetLst` guard below, so `aType` is never semantically observed.
              (negative, sigmaBound, target) = case appTerm of
                A.Arrow [inner] (A.Conclusion DdB.Bot) | WB.enableNegativeOracle setting ->
                  case A.arrowNotat inner of
                    -- ¬(x:entity)✕B(x,args), as produced from sentences such as 「太郎は猫ではない」
                    A.ArrowSigma' [boundType] body | boundType == A.dt2Arrow DdB.Entity -> (True, True, body)
                    A.ArrowSigma' [body, boundType] (A.Conclusion DdB.Top) | boundType == A.dt2Arrow DdB.Entity -> (True, True, body)
                    _ -> (True, False, inner)
                _ -> (False, False, appTerm)
              (targetLst,shoudBeConForBig) = disassemble target
              -- targetLst holds the arguments in reverse application order: [arg1, ..., argN]
              -- where arg1 is the innermost argument (e.g. Var 0 in `((猫 太郎) 0)` -> targetLst = [0, 太郎]).
              -- In the Σ case, arg1 must be the bound variable (Var 0) and must not occur in the other
              -- arguments; the other arguments (at least one) must match those of the context predicate
              -- after removing the binder, while the context predicate's arg1 may be anything.
              -- For non-Σ negative goals (such as `¬#人間(x)` or `¬#人間(e, x)` in anaphora resolution),
              -- also allow matching a 1-arg goal `[x]` against a 2-arg context predicate `[_, x]`.
              argsMatch targetLst' =
                if sigmaBound
                  then case (targetLst, targetLst') of
                    (A.Conclusion (DdB.Var 0) : rest, _ : rest') ->
                      not (null rest)
                      && not (any (A.thereIsVar 0) rest)
                      && map (\t -> A.shiftIndices t 0 0) rest' == map (\t -> A.shiftIndices t (-1) 0) rest
                    _ -> False
                  else targetLst' == targetLst
                    || (negative && case (targetLst, targetLst') of
                          ([arg], [_, arg']) -> arg' == arg
                          _ -> False)
              normalizePredName name =
                let base = T.takeWhile (/= '/') (T.dropWhile (`elem` ("#＃" :: String)) name)
                in if T.null base then name else base
          in case (shoudBeConForBig,null targetLst) of
              (A.Conclusion (DdB.Con big),False) ->
                  let 
                    forwardedTrees = WB.trees $ F.forwardContext (WB.enableEq setting) sig var
                    filteredTreesIO =  -- (Monad m) => (a -> m Bool) -> [a] -> m [a]
                      CM.filterM 
                        (\tree -> 
                          let (targetLst',shouldBeConForSmall) = disassemble $ A.typefromAJudgment (A.downSide' tree)
                          in
                            case shouldBeConForSmall of
                              A.Conclusion (DdB.Con small) -> {--D.trace ("askOracle" ++" target : "++(show target)++" "++(show target')++" "++"small : "++(show small)++ " big :" ++(show big)) $--} 
                                if argsMatch targetLst' 
                                  then let rawScore = oracleFun small big
                                           score = if not negative || rawScore > 0
                                                     then rawScore
                                                     else oracleFun (normalizePredName small) (normalizePredName big)
                                       -- oracleBuilder uses 0 for unknown words. Do not treat those as negative.
                                       in return $ if negative then score > 0 && score <= WB.oracleThreshold setting
                                                               else score > WB.oracleThreshold setting
                                  else return False
                              _ -> return False
                        )
                        forwardedTrees
                    subgoalsetsIO = filteredTreesIO >>= \filteredTrees -> return $ 
                                      map 
                                        (\tree ->
                                          let
                                            term = A.termfromAJudgment $ A.downSide' tree
                                          in WB.SubGoalSet QT.Con (M.Just tree) [] (A.AJudgment sig var (A.ArrowApp (A.Conclusion $ DdB.Con (if negative then "oracleNeg" else "oracle")) term) appTerm, [])
                                        )
                                        (L.nub filteredTrees)
                  in subgoalsetsIO >>= \subgoalsets -> return (subgoalsets,"")
              _ -> return ([],"not oracle target")
        (Nothing,message) -> return ([],message)
    )
    (WB.oracle setting )

-- | dne
-- 
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | deduce   | input goal     | \( \Gamma \vdash  \text{Nothing} : l \)                                                                          |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( l \equiv [H] \text{ and }H \not \equiv \bot \text{ and }H \not \equiv \text{type and H is not already DNEd }\)|
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | forwardedtrees | \( [] \)                                                                                                         |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoal        | \( \Gamma \vdash \text{Nothing} : [\neg \neg H] \)                                                               |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | dSide          | \(\Gamma \vdash dne(var(-2)) : H \)                                                                              |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"dne" Nothing [ subgoal1 ] dside} \)                                                                    |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
-- | typecheck| input goal     | \( \Gamma \vdash  \text{Just} t : l \)                                                                           |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | assertion      | \( t \text{ is dne(a) and } l \equiv [H] \)                                                                      |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | forwardedtrees | \( [] \)                                                                                                         |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoal        | \( \Gamma \vdash \text{Just} a : [\neg \neg H] \)                                                                |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | dSide          | \(\Gamma \vdash dne(a)  : H \)                                                                                   |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | subgoalSet     | \( \text{"dne" Nothing [ subgoal1 ] dside} \)                                                                    |
-- |          +----------------+------------------------------------------------------------------------------------------------------------------+
-- |          | output         | \( [subgoalSet] \)                                                                                               |
-- +----------+----------------+------------------------------------------------------------------------------------------------------------------+
dne :: WB.Rule

dne goal _
  | termRulesOut " dne " goal = return ([],WB.exitMessage (WB.TermMisMatch (WB.termFromGoal goal)) QT.DNE)
dne goal setting = 
  case WB.acceptableType QT.PiE goal False [(A.Conclusion DdB.Kind),A.aType ] of
    (M.Nothing,message) -> -- point1 : typeMisMatch
      return ([],T.append "dne- " message)
    (M.Just (A.Arrow [A.Arrow _ (A.ArrowEnum (A.EnumLabel "bot") [])] (A.ArrowEnum (A.EnumLabel "bot") [])),_) -> 
      return ([],"duplicate DNE")
    (M.Just arrowType,_) ->
      let (sig,var) = WB.conFromGoal goal
          premiseTerm = argOfInternalConstant " dne " (WB.termFromGoal goal)
          subgoalsets = let
              targetTerm = WB.generatedTempTerm (sig,A.aCon "dummyInDNE") (T.pack $show 0)
              dSideTerm = A.ArrowApp (A.aCon $T.pack " dne ") (targetTerm)
              dSide = A.AJudgment sig var dSideTerm arrowType
              dSideSubstLst = [WB.SubstSet [] targetTerm 0]
              subgoal1 = -- arrowType の型が Type であるかを確認する
                WB.SubGoal
                  ( WB.Goal sig var (M.Just arrowType) [A.aType])
                  []
                  (M.Nothing,M.Nothing)
                  WB.OneProof
              -- a premise leaves the rule inside `dne`, where no later subgoal can use it
              subgoal2 = let
                  goal = WB.Goal sig var M.Nothing [A.Arrow [A.Arrow [arrowType] (A.ArrowEnum (A.EnumLabel "bot") [])] (A.ArrowEnum (A.EnumLabel "bot") [])]
                in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.AllProof
            in [WB.SubGoalSet QT.DNE M.Nothing [subgoal1,subgoal2] (dSide,dSideSubstLst)]
        in return (subgoalsets,"")

efq goal _
  | termRulesOut " efq " goal = return ([],WB.exitMessage (WB.TermMisMatch (WB.termFromGoal goal)) QT.EFQ)
efq goal setting = 
   case WB.acceptableType QT.PiE goal False [(A.ArrowEnum (A.EnumLabel "bot") [])] of
    (M.Nothing,message) -> -- point1 : typeMisMatch
      return([],T.append "efq- " message)
    (M.Just arrowType,_) ->
      let (sig,var) = WB.conFromGoal goal
          premiseTerm = argOfInternalConstant " efq " (WB.termFromGoal goal)
          subgoalsets = let
              targetTerm = WB.generatedTempTerm (sig,A.aCon "dummyInEFQ") (T.pack $show 0)
              dSideTerm = A.ArrowApp (A.aCon $T.pack " efq ") targetTerm
              dSide = A.AJudgment sig var dSideTerm arrowType
              dSideSubstLst = [WB.SubstSet [] targetTerm 0]
              subgoal1 = -- arrowType の型が Type であるかを確認する
                WB.SubGoal
                  ( WB.Goal sig var (M.Just arrowType) [A.aType])
                  []
                  (M.Nothing,M.Nothing)
                  WB.OneProof
              -- a premise leaves the rule inside `efq`, where no later subgoal can use it
              subgoal2 = let
                  goal = WB.Goal sig var M.Nothing [A.ArrowEnum (A.EnumLabel "bot") []]
                in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.AllProof
            in [WB.SubGoalSet QT.EFQ M.Nothing [subgoal1,subgoal2] (dSide,dSideSubstLst)]
        in return (subgoalsets,"")


-- | The premise of a given `( dne  t)` / `( efq  t)`, so that the subgoal for
-- the premise follows `t` instead of searching for its own proof.
argOfInternalConstant :: T.Text -> M.Maybe A.Arrowterm -> M.Maybe A.Arrowterm
argOfInternalConstant name maybeTerm = case fmap (A.arrowNotat . A.betaReduce) maybeTerm of
  M.Just (A.ArrowApp (A.Conclusion (DdB.Con c)) t) | c == name -> M.Just t
  _ -> M.Nothing

-- | The term of a `dne` / `efq` node is always `( dne  …)` / `( efq  …)`, so
-- with a given term of another form the node would be filtered out after an
-- unguided search for its premise.
termRulesOut :: T.Text -> WB.Goal -> Bool
termRulesOut name goal =
  M.isJust (WB.termFromGoal goal) && M.isNothing (argOfInternalConstant name (WB.termFromGoal goal))

disjForm :: WB.Rule
disjForm goal setting= 
  case WB.acceptableType QT.DisjF goal True [(A.Conclusion DdB.Type)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      case WB.termFromGoal goal of
        M.Just (A.ArrowDisj a b) ->
          let (sig,var) = WB.conFromGoal goal
              subgoalset = 
                let dside = A.AJudgment sig var (A.ArrowDisj a b) arrowType
                    subgoalForA =
                      let goal = WB.Goal sig var (M.Just a) [(A.Conclusion DdB.Type)]
                      in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                    subgoalForB =
                      let goal = WB.Goal sig var (M.Just b) [(A.Conclusion DdB.Type)]
                      in WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                in WB.SubGoalSet QT.DisjF M.Nothing [subgoalForA,subgoalForB] (dside,[])
          in return ([subgoalset],"")
        term -> -- if term is M.Nothing or M.Just `not Arrow type`, return WB.TermMisMatch
          return ([],WB.exitMessage (WB.TermMisMatch term) QT.DisjF)

disjIntro :: WB.Rule
-- targetSigma = A.ArrowSigma' [A.Arrow [A.aCon $ T.pack "A"] (A.ArrowApp (A.aCon $ T.pack "B") (A.aVar 0))] (A.Arrow [A.aCon $ T.pack "A"] (A.ArrowApp (A.ArrowApp (A.aCon $ T.pack "C") (A.aVar 0)) (A.ArrowApp (A.aVar 1) (A.aVar 0)))) 
-- について、shiftIndices term -1 0 が A -> C 0 0 0 になっちゃう問題。shiftIndices  -1 を使うのが向いていない説がある。
disjIntro goal setting = 
  case WB.acceptableType QT.DisjI goal False [] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just (A.ArrowDisj a b),_) -> 
      let (sig,var) = WB.conFromGoal goal
          subgoalsets = 
            case WB.termFromGoal goal of
              (Just (A.ArrowIota A.ArrowFst m)) ->
                let subgoalsetForA = 
                      let dSide = A.AJudgment sig var (A.ArrowIota A.ArrowFst m) (A.ArrowDisj a b)
                          goal = WB.Goal sig var (M.Just m) [a]
                          subgoal = WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                      in WB.SubGoalSet QT.DisjI M.Nothing [subgoal] (dSide,[])
                in [subgoalsetForA]
              (Just (A.ArrowIota A.ArrowSnd n)) ->
                let subgoalsetForB = 
                      let dSide = A.AJudgment sig var (A.ArrowIota A.ArrowSnd n) (A.ArrowDisj a b)
                          goal = WB.Goal sig var (M.Just n) [b]
                          subgoal = WB.SubGoal goal [] (M.Nothing,M.Nothing) WB.OneProof
                      in WB.SubGoalSet QT.DisjI M.Nothing [subgoal] (dSide,[])
                in [subgoalsetForB]
              _ -> 
                let subgoalsetForA =
                      let m = WB.generatedTempTerm (sig, A.ArrowDisj a b) (T.pack $ show 0)
                          substLst = [WB.SubstSet [] m 0]
                          dSide = A.AJudgment sig var (A.ArrowIota A.ArrowFst m) (A.ArrowDisj a b)
                          goal = WB.Goal sig var M.Nothing [a]
                          subgoal = WB.SubGoal goal substLst (M.Nothing,M.Nothing) WB.AllProof
                      in WB.SubGoalSet QT.DisjI M.Nothing [subgoal] (dSide,substLst)
                    subgoalsetForB =
                      let n = WB.generatedTempTerm (sig, A.ArrowDisj a b) (T.pack $ show 0)
                          substLst = [WB.SubstSet [] n 0]
                          dSide = A.AJudgment sig var (A.ArrowIota A.ArrowSnd n) (A.ArrowDisj a b)
                          goal = WB.Goal sig var M.Nothing [b]
                          subgoal = WB.SubGoal goal substLst (M.Nothing,M.Nothing) WB.AllProof
                      in WB.SubGoalSet QT.DisjI M.Nothing [subgoal] (dSide,substLst)
                in [subgoalsetForA,subgoalsetForB]
            in return (subgoalsets,"")
    (Just a,message) -> -- point3 : typeMisMatch
      return ([],WB.exitMessage (WB.TypeMisMatch a) QT.SigmaI)

disjElim :: WB.Rule
disjElim goal setting = 
  case WB.acceptableType QT.DisjE goal False [(A.Conclusion DdB.Kind)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      let (sig,var) = WB.conFromGoal goal
          maybeTerm = WB.termFromGoal goal
          termsInProofTerm = let -- [b,a,f] for (f(a))(b)
            maybeTermsInUnpackTerm appTerm =
                case appTerm of 
                  A.ArrowUnpack p l m n -> [p,l,m,n]
                  f -> [f]
            in maybe [] maybeTermsInUnpackTerm maybeTerm
          termIsNotUnpackType = (length termsInProofTerm == 1) -- When termsInProofTerm is a list with one element, the term is not appType
          isDeduce = null termsInProofTerm
      in if termIsNotUnpackType -- point2 : termMisMatch
        then return ([],WB.exitMessage (WB.TermMisMatch maybeTerm) QT.DisjE)
        else
          let
            forwardedTree = WB.trees $ F.forwardContext False sig var -- Set enableEq to False to avoid the eqIntro branch for the upper part of the tree.
            usedDisJointLst = WB.usedDisJoint $ WB.sStatus setting
            isUsedDisjTerm t = any (A.sameTerm ((sig,var),t)) usedDisJointLst
            disjTermTypePairs = M.catMaybes $ map (\tree -> case A.typefromAJudgment $ A.downSide' tree of A.ArrowDisj a b -> (if not (isUsedDisjTerm (A.termfromAJudgment $ A.downSide' tree)) then M.Just (((A.termfromAJudgment $ A.downSide' tree),A.ArrowDisj a b),tree) else M.Nothing) ; _ -> M.Nothing) forwardedTree
            disjArrowTermTypePairs = M.catMaybes $ map (\tree -> case A.typefromAJudgment $ A.downSide' tree of A.Arrow d (A.ArrowDisj a b) -> (if not (isUsedDisjTerm (A.termfromAJudgment $ A.downSide' tree)) then M.Just (((A.termfromAJudgment $ A.downSide' tree),A.ArrowDisj a b),tree) else M.Nothing); _ -> M.Nothing) forwardedTree
            possibleDisj = L.nub $ snd $ unzip $  fst $ unzip $ (disjTermTypePairs ++ disjArrowTermTypePairs)
            subDisjTerms = M.catMaybes $ map (\(subDisjType,(ex,aTerm)) -> case subDisjType of (M.Just (A.ArrowDisj a b)) -> M.Just (aTerm,((A.ArrowDisj a b),ex)); _ -> M.Nothing) (A.subTermTypes ((sig,var),[]) arrowType)
            lCandidates = 
                M.catMaybes
                  (map
                  (\((term,disj),tree) -> -- ((maybeTerm,label),maybeTree)
                    let needed = term `notElem` (map fst subDisjTerms)
                    in if needed then M.Just ((M.Nothing,disj),M.Just tree) else M.Nothing
                  )
                  (disjTermTypePairs ++ disjArrowTermTypePairs) )
                ++
                (L.nub $ map
                  (\(term,(disj,ex)) ->
                    let maybeTree = lookup (term,disj) (disjTermTypePairs ++ disjArrowTermTypePairs)
                    in ((M.Just term,disj),maybeTree)
                  )
                  subDisjTerms)
            dSideSubstLst = map (\num -> WB.SubstSet [] (WB.generatedTempTerm (sig,arrowType) (T.pack $ show num)) num) [0..3]
            dSideSubstLstTerms = map (\(WB.SubstSet _ term _) -> term) dSideSubstLst
            unpackTerm = A.ArrowUnpack (dSideSubstLstTerms !! 3) (dSideSubstLstTerms !! 2) (dSideSubstLstTerms !! 1) (dSideSubstLstTerms !! 0)
            hypJudgmentsFor t = filter (\j -> length (A.partialSubstSetaTerm (A.typefromAJudgment j) (A.aVar 0) t) > 1) (map A.downSide' forwardedTree)
            candidates =
              map (\c -> (c, True)) lCandidates
              ++ (if not isDeduce then [] else
                    concatMap
                      (\((term,disj),tree) ->
                        if term `notElem` (map fst subDisjTerms) && not (null (hypJudgmentsFor term))
                          then [(((M.Just term,disj),M.Just tree),False)]
                          else [])
                      disjTermTypePairs)
            subgoalsets =
              concatMap
                (\(((maybeLTerm,lType),maybeTree),fromLCandidates) ->
                  let A.ArrowDisj disjFst disjSnd = lType
                      lSubGoal = WB.SubGoal (WB.Goal sig var maybeLTerm [lType]) [] (M.Nothing,M.Nothing) (WB.oneProofIfTerm maybeLTerm WB.AllProof)
                      tempTerm = WB.generatedTempTerm (sig,A.aCon "dummyInDisjE") "1"
                      pType = A.Arrow [lType] A.aType
                      plmnGoalWithPterm pTerm =
                        let mType = A.Arrow [disjFst] (A.arrowSubst (A.shiftIndices (A.betaReduce (A.ArrowApp pTerm (A.ArrowIota A.ArrowFst tempTerm))) 1 0) (A.aVar 0) tempTerm)
                            nType = A.Arrow [disjSnd] (A.arrowSubst (A.shiftIndices (A.betaReduce (A.ArrowApp pTerm (A.ArrowIota A.ArrowSnd tempTerm))) 1 0) (A.aVar 0) tempTerm)
                            mSubGoal = WB.SubGoal (WB.Goal sig var (if isDeduce then M.Nothing else M.Just (termsInProofTerm !! 2)) [mType]) [] (M.Nothing,M.Nothing) (if isDeduce then WB.AllProof else WB.OneProof)
                            nSubGoal = WB.SubGoal (WB.Goal sig var (if isDeduce then M.Nothing else M.Just (termsInProofTerm !! 3)) [nType]) [] (M.Nothing,M.Nothing) (if isDeduce then WB.AllProof else WB.OneProof)
                        in [WB.SubGoal (WB.Goal sig var (M.Just pTerm) [pType]) [] (M.Nothing,M.Nothing) WB.OneProof,lSubGoal,mSubGoal,nSubGoal]
                      hypChoices =
                        (if fromLCandidates then [M.Nothing] else [])
                        ++ (if isDeduce then maybe [] (\t -> map M.Just (hypJudgmentsFor t)) maybeLTerm else [])
                  in concatMap
                       (\maybeHyp ->
                         let pTerms =
                               case (maybeLTerm, maybeHyp) of
                                 (M.Nothing, M.Nothing) -> [A.ArrowLam (A.arrowSubst (A.shiftIndices arrowType 1 0) (A.aVar 0) tempTerm)]
                                 (M.Just lTerm, M.Nothing) -> map (\t -> A.ArrowLam (A.arrowSubst (A.shiftIndices t 1 0) (A.aVar 0) tempTerm)) (A.partialSubstSetaTerm arrowType tempTerm lTerm)
                                 (M.Just lTerm, M.Just hJ) ->
                                   let hypParts = filter (\hp -> length (A.partialSubstSetaTerm hp (A.aVar 0) tempTerm) > 1) (A.partialSubstSetaTerm (A.typefromAJudgment hJ) tempTerm lTerm)
                                       goalParts = A.partialSubstSetaTerm (A.shiftIndices arrowType 1 0) tempTerm (A.shiftIndices lTerm 1 0)
                                   in concatMap (\hp -> map (\gp -> A.ArrowLam (A.arrowSubst (A.shiftIndices (A.Arrow [hp] gp) 1 0) (A.aVar 0) tempTerm)) goalParts) hypParts
                                 _ -> []
                             dSide = A.AJudgment sig var (maybe unpackTerm (\hJ -> A.ArrowApp unpackTerm (A.termfromAJudgment hJ)) maybeHyp) arrowType
                         in map (\pTerm -> WB.SubGoalSet QT.DisjE (maybeTree) (plmnGoalWithPterm pTerm) (dSide,dSideSubstLst)) pTerms)
                       hypChoices
                )
                candidates
          in return (subgoalsets,"")

enumForm :: WB.Rule
enumForm goal setting = 
  case WB.acceptableType QT.EnumF goal True [(A.Conclusion DdB.Type)] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      case (WB.termFromGoal goal,WB.conFromGoal goal) of
        (M.Just (A.ArrowEnum label constLst),(sig,var)) -> 
          return ([WB.SubGoalSet QT.EnumF M.Nothing [] (A.AJudgment sig var (A.ArrowEnum label constLst) arrowType,[])],"")
        (term,_) -> -- if term is M.Nothing or M.Just `not Arrow type`, return WB.TermMisMatch
          return ([],WB.exitMessage (WB.TermMisMatch term) QT.DisjF)

enumIntro :: WB.Rule
enumIntro goal setting = 
    case WB.acceptableType QT.EnumI goal False [] of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just (A.ArrowEnum label constLst),_) -> 
      let (sig,var) = WB.conFromGoal goal
          subgoalsets = 
            case WB.termFromGoal goal of
              (Just (A.ArrowConst label' num const)) -> 
                if label == label' then [WB.SubGoalSet QT.EnumI M.Nothing [] (A.AJudgment sig var (A.ArrowConst label' num const) (A.ArrowEnum label constLst),[])] else []
              Nothing -> 
                zipWith (\const id-> WB.SubGoalSet QT.EnumI M.Nothing [] (A.AJudgment sig var (A.ArrowConst label id const) (A.ArrowEnum label constLst),[])) constLst [0..]
              _ -> []
            in return (subgoalsets,"")
    (Just a,message) -> -- point3 : typeMisMatch
      return ([],WB.exitMessage (WB.TypeMisMatch a) QT.SigmaI)

                      {- |
  NOTE: Why Partial Substitution is Necessary for Predicate Extraction ({}E)

  Full substitution (replacing all occurrences of the target term M in the goal)
  is insufficient during backward proof search because it can break dependencies
  on hypotheses in the context Gamma.

  Example:
    Context Gamma:
      v1 : {ochako, hanako}
      v2 : friend(v1, hanako)
      v3 : friend(v1, ochako)
    Goal:
      ? : friend(v1, v1)

  1. Full Substitution: P = \z -> friend(z, z)
     - Subgoal 1 (z = ochako) : friend(ochako, ochako)
     - Subgoal 2 (z = hanako) : friend(hanako, hanako)
     --> FAILS: Neither subgoal matches v2 or v3 in Gamma.

  2. Partial Substitution: P = \z -> friend(v1, z)  [keeping the 1st v1 intact]
     - Subgoal 1 (z = ochako) : friend(v1, ochako)  --> Solved by v3!
     - Subgoal 2 (z = hanako) : friend(v1, hanako)  --> Solved by v2!
     --> SUCCEEDS!

  Therefore, we must generate all 2^k partial substitutions (the powerset of
  target occurrences) to find a valid predicate P.
-}
enumElim :: WB.Rule
enumElim goal setting =
  case (WB.acceptableType QT.EnumE goal False [(A.Conclusion DdB.Kind)]) of
    (Nothing,message) -> -- point1 : typeMisMatch
      return ([],message)
    (Just arrowType,_) -> 
      let (sig,var) = WB.conFromGoal goal
          maybeTerm = WB.termFromGoal goal
          termsInProofTerm = let -- [b,a,f] for (f(a))(b)
            maybeTermsInCaseTerm appTerm =
                case appTerm of 
                  A.ArrowCase p m termLst -> (p:(m:termLst))
                  f -> [f]
            in maybe [] maybeTermsInCaseTerm maybeTerm
          termIsNotCaseType = (length termsInProofTerm == 1) -- When termsInProofTerm is a list with one element, the term is not appType
          isDeduce = null termsInProofTerm
      in if (not isDeduce) && termIsNotCaseType -- point2 : termMisMatch
        then return ([],WB.exitMessage (WB.TermMisMatch maybeTerm) QT.EnumE)
        else 
          let forwardedTree = WB.trees $ F.forwardContext False sig var  -- Set enableEq to False to avoid the eqIntro branch for the upper part of the tree.
              usedEnumLst = WB.usedEnum $ WB.sStatus setting
              isUsedEnumTerm t = any (A.sameTerm ((sig,var),t)) usedEnumLst
              enumTermTypePairs = M.catMaybes $ map (\tree -> case A.typefromAJudgment $ A.downSide' tree of A.ArrowEnum a b -> let t = A.termfromAJudgment $ A.downSide' tree in if not (isUsedEnumTerm t) then M.Just ((t,A.ArrowEnum a b),tree) else M.Nothing ; _ -> M.Nothing) forwardedTree
              enumArrowTermTypePairs = M.catMaybes $ map (\tree -> case A.typefromAJudgment $ A.downSide' tree of A.Arrow _ (A.ArrowEnum a b) -> M.Just (((A.termfromAJudgment $ A.downSide' tree),A.ArrowEnum a b),tree); _ -> M.Nothing) forwardedTree
              possibleEnums = L.nub $ snd $ unzip $  fst $ unzip $ (enumTermTypePairs ++ enumArrowTermTypePairs)
              constsInArrowType' = filter (\((maybeMTerm,_),_) -> maybe True (not . isUsedEnumTerm) maybeMTerm) $ L.nub $ A.constsInaTerm enumTermTypePairs enumArrowTermTypePairs arrowType -- [(const,enumLabel)]
              constsInArrowType =
                M.catMaybes
                  (map
                  (\((term,enum),tree) -> -- ((maybeTerm,label),maybeTree)
                    let needed = case enum of A.ArrowEnum a _ -> (a `notElem` (snd $ unzip $ fst $ unzip constsInArrowType')) && not (isUsedEnumTerm term);_ -> False
                        label = case enum of A.ArrowEnum a _ -> a; _ -> A.EnumLabel "dummy"
                    in if needed then M.Just ((M.Nothing,label),M.Just tree) else M.Nothing
                  )
                  (enumTermTypePairs ++ enumArrowTermTypePairs) )
                ++
                map
                  (\((maybeTerm,label),maybeTree) ->
                    let maybeTree' = maybe (lookup label [ (l,tree) | ((_, A.ArrowEnum l _), tree) <- (enumTermTypePairs ++ enumArrowTermTypePairs)]) (M.Just) maybeTree
                    in ((maybeTerm,label),maybeTree')
                  )
                  constsInArrowType'
              hypJudgmentsFor t = filter (\j -> length (A.partialSubstSetaTerm (A.typefromAJudgment j) (A.aVar 0) t) > 1) (map A.downSide' forwardedTree)
              candidates = map (\c -> (c, True)) constsInArrowType ++ (if not isDeduce then [] else
                  concatMap
                    (\((t,enum),tree) ->
                      case enum of
                        A.ArrowEnum lab _ ->
                          if not (any (\((mt,_),_) -> mt == M.Just t) constsInArrowType) && not (null (hypJudgmentsFor t))
                            then [(((M.Just t, lab), M.Just tree), False)]
                            else []
                        _ -> [])
                    enumTermTypePairs)
              pTermCandidates maybeMTerm maybeHyp =
                case (maybeMTerm, maybeHyp) of
                  (M.Nothing, M.Nothing) -> [A.ArrowLam arrowType]
                  (M.Just mTerm', M.Nothing) -> map A.ArrowLam (A.partialSubstSetaTerm arrowType (A.aVar 0) mTerm')
                  (M.Just mTerm', M.Just hJ) ->
                    let hType = A.typefromAJudgment hJ
                        hypParts = filter (/= hType) (A.partialSubstSetaTerm hType (A.aVar 0) mTerm')
                        goalParts = A.partialSubstSetaTerm (A.shiftIndices arrowType 1 0) (A.aVar 1) (A.shiftIndices mTerm' 1 0)
                    in concatMap (\hp -> map (\gp -> A.ArrowLam (A.dt2Arrow (A.arrow2DT (A.Arrow [hp] gp)))) goalParts) hypParts
                  _ -> []
              subgoalsets =
                  concatMap
                  (\(((maybeMTerm,label),maybeTree),fromGoal) ->
                    case (filter (\enum -> case enum of (A.ArrowEnum a _) -> a==label; _-> False) possibleEnums) of 
                      [(A.ArrowEnum _ constLst)] -> 
                        let mType = A.ArrowEnum label constLst
                            mTerm = if isDeduce then maybeMTerm else M.Just (termsInProofTerm !! 1)
                            mSubGoal = WB.SubGoal (WB.Goal sig var mTerm [mType]) [] (M.Nothing,M.Nothing) (WB.oneProofIfTerm mTerm WB.AllProof)
                            dSideSubstLst = map (\num -> WB.SubstSet [] (WB.generatedTempTerm (sig,arrowType) (T.pack $ show num)) num) [0..((length constLst) + 1)]
                            dSideSubstLstTerms = map (\(WB.SubstSet _ term _) -> term) dSideSubstLst
                            caseTerm = A.ArrowCase (dSideSubstLstTerms !! ((length dSideSubstLstTerms) - 2)) (dSideSubstLstTerms !! ((length dSideSubstLstTerms) - 1)) (reverse $ init $ init $ dSideSubstLstTerms)
                            pType = A.Arrow [mType] A.aType
                            hypChoices =
                              (if fromGoal then [M.Nothing] else [])
                              ++ (if isDeduce then maybe [] (\t -> map M.Just (hypJudgmentsFor t)) maybeMTerm else [])
                            mkSubgoalset maybeHyp pTerm =
                              let pSubGoal = WB.SubGoal (WB.Goal sig var (M.Just pTerm) [pType]) [] (M.Nothing,M.Nothing) WB.OneProof
                                  nSubGoals =
                                    map
                                      (\((a,maybeN),num) -> WB.SubGoal (WB.Goal sig var maybeN [A.betaReduce (A.ArrowApp pTerm (A.ArrowConst label num a))]) [] (M.Nothing,M.Nothing) (WB.oneProofIfTerm maybeN WB.AllProof))
                                      (if isDeduce then zip (map (\const -> (const,M.Nothing)) constLst) [0..] else zip (zip constLst (map M.Just (tail $ tail termsInProofTerm))) [0..])
                                  dSide = A.AJudgment sig var (maybe caseTerm (\hJ -> A.ArrowApp caseTerm (A.termfromAJudgment hJ)) maybeHyp) arrowType
                              in WB.SubGoalSet QT.EnumE maybeTree (mSubGoal:(pSubGoal:nSubGoals)) (dSide,dSideSubstLst)
                        in concatMap (\maybeHyp -> map (mkSubgoalset maybeHyp) (pTermCandidates maybeMTerm maybeHyp)) hypChoices
                      _ -> []
                    )
                  candidates
          in return (subgoalsets,"")