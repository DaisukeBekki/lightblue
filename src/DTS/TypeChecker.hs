{-# LANGUAGE RecordWildCards #-}

{-|
Copyright   : (c) Daisuke Bekki, 2024
Licence     : All right reserved
Maintainer  : Daisuke Bekki <bekki@is.ocha.ac.jp>
Stability   : beta

Type checker for Underspecified Dependent Type Theory (Bekki forthcoming).
-}
module DTS.TypeChecker (
  typeInfer
  , typeCheck
  , nullProver
  --, sequentialTypeCheck
  ) where

import Control.Applicative ((<|>)) --base
import Control.Monad (guard,when)  --base
import Control.Monad.State (lift)  
import ListT (ListT(..),fromFoldable) --list-t
import qualified System.IO as S           --base
import qualified Data.Text.Lazy as T --text
import qualified Data.Text.Lazy.IO as T --text
import Interface.Text (SimpleText(..))
import Interface.Tree (Tree(..),node)
import qualified DTS.DTTdeBruijn as DTTdB
import qualified DTS.DTTwithName as DTTwN
import qualified DTS.UDTTdeBruijn as UDTTdB
import qualified DTS.UDTTwithName as UDTTwN
import qualified DTS.QueryTypes as QT

type DTTProofDiagram = Tree QT.DTTrule (DTTdB.Judgment)

-- | A skeltal prover
nullProver :: QT.ProverBuilder
nullProver _ _ = fromFoldable []

-- | The default type inference for UDTT
typeInfer :: QT.TypeInferer -- | QT.Prover -> Bool -> UDTTdB.TypeInferQuery -> ListT IO QT.TypeCheckResult
typeInfer prover verbose tiq@(UDTTdB.TypeInferQuery sig ctx trm) = do
  let typeCheck' = typeCheck prover verbose
      typeInfer' = typeInfer prover verbose
  when verbose $ lift $ do
                        T.hPutStr S.stderr "query: "
                        T.hPutStrLn S.stderr $ toText $ UDTTwN.fromDeBruijnTypeInferQuery tiq
  case trm of -- sig:Signature, ctx:Context, trm:Preterm DTT, typ:Preterm DTT
    UDTTdB.Var i -> do
      when (i >= length ctx) $ do
        let msg = T.concat [T.pack (show i), " is out of bound in the context: ", toText ctx]
        when verbose $ lift $ T.hPutStrLn S.stderr msg
        fail $ T.unpack msg
      return' verbose $ Tree QT.Var (DTTdB.Judgment sig ctx (DTTdB.Var i) (DTTdB.shiftIndices (ctx!!i) (i+1) 0)) []
    UDTTdB.Con t -> do
      let termAs = snd $ unzip $ filter (\(key,_) -> key == t) sig
      if termAs == []
        then do
          let msg = T.concat ["No constant symbol for ", t]
          when verbose $ lift $ T.hPutStrLn S.stderr msg
          fail $ T.unpack msg
        else do
          termA <- fromFoldable termAs
          return' verbose $ Tree QT.Con (DTTdB.Judgment sig ctx (DTTdB.Con t) termA) []
    UDTTdB.Type -> return' verbose $ Tree QT.TypeF (DTTdB.Judgment sig ctx DTTdB.Type DTTdB.Kind) []
    UDTTdB.Pi termA termB -> do
      diagramA <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termA
      let termA' = DTTdB.trm $ node diagramA
          typA'  = DTTdB.typ $ node diagramA
      guard $ case typA' of
                DTTdB.Type -> True
                DTTdB.Kind -> True
                _ -> False
      diagramB <- typeInfer' $ UDTTdB.TypeInferQuery sig (termA':ctx) termB
      let termB' = DTTdB.trm $ node diagramB
          typB'  = DTTdB.typ $ node diagramB
      guard $ case (typA',typB') of
                (DTTdB.Type,DTTdB.Type) -> True
                (DTTdB.Type,DTTdB.Kind) -> True
                (DTTdB.Kind,DTTdB.Kind) -> True
                _ -> False
      return' verbose $ Tree QT.PiF (DTTdB.Judgment sig ctx (DTTdB.Pi termA' termB') typB') [diagramA,diagramB]
    UDTTdB.App termM termN -> do
      diagramM <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termM
      let termM' = DTTdB.trm $ node diagramM
          typeM  = DTTdB.typ $ node diagramM
      guard $ case typeM of (DTTdB.Pi _ _) -> True; _ -> False
      let (DTTdB.Pi termA termB) = typeM
      diagramN <- typeCheck' $ UDTTdB.Judgment sig ctx termN termA
      let termN' = DTTdB.trm $ node diagramN
          termB' = DTTdB.betaReduce $ (DTTdB.shiftIndices (DTTdB.subst termB (DTTdB.shiftIndices termN' 1 0) 0) (-1) 0)
      return' verbose $ Tree QT.PiE (DTTdB.Judgment sig ctx (DTTdB.App termM' termN') termB') [diagramM, diagramN]
    UDTTdB.Sigma termA termB -> do
      diagramA <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termA
      let termA' = DTTdB.trm $ node diagramA
          typA'  = DTTdB.typ $ node diagramA
      guard $ case typA' of
                DTTdB.Type -> True
                DTTdB.Kind -> True
                _ -> False
      diagramB <- typeInfer' $ UDTTdB.TypeInferQuery sig (termA':ctx) termB
      let termB' = DTTdB.trm $ node diagramB
          typB'  = DTTdB.typ $ node diagramB
      guard $ case (typA',typB') of
                (DTTdB.Type,DTTdB.Type) -> True
                (DTTdB.Type,DTTdB.Kind) -> True
                (DTTdB.Kind,DTTdB.Type) -> True -- wrap ruleのための救済。DTSでは本来不可。
                (DTTdB.Kind,DTTdB.Kind) -> True
                _ -> False
      return' verbose $ Tree QT.SigmaF (DTTdB.Judgment sig ctx (DTTdB.Sigma termA' termB') typB') [diagramA,diagramB]
    UDTTdB.Proj UDTTdB.Fst termM -> do
      diagramM <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termM
      let termM' = DTTdB.trm $ node diagramM
          typeM' = DTTdB.typ $ node diagramM
      guard $ case typeM' of (DTTdB.Sigma _ _) -> True; _ -> False
      let (DTTdB.Sigma termA _) = typeM'
      return' verbose $ Tree QT.SigmaE (DTTdB.Judgment sig ctx (DTTdB.Proj DTTdB.Fst termM') termA) [diagramM]
    UDTTdB.Proj UDTTdB.Snd termM -> do
      diagramM <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termM
      let termM' = DTTdB.trm $ node diagramM
          typeM' = DTTdB.typ $ node diagramM
      guard $ case typeM' of (DTTdB.Sigma _ _) -> True; _ -> False
      let (DTTdB.Sigma _ termB) = typeM'
          termB' = DTTdB.betaReduce $ DTTdB.shiftIndices (DTTdB.subst termB (DTTdB.shiftIndices (DTTdB.Proj DTTdB.Fst termM') 1 0) 0) (-1) 0
      return' verbose $ Tree QT.SigmaE (DTTdB.Judgment sig ctx (DTTdB.Proj DTTdB.Snd termM') termB') [diagramM]
    UDTTdB.Disj termA termB -> do
      diagramA <- typeCheck' $ UDTTdB.Judgment sig ctx termA DTTdB.Type
      let termA' = DTTdB.trm $ node diagramA
      diagramB <- typeCheck' $ UDTTdB.Judgment sig ctx termB DTTdB.Type
      let termB' = DTTdB.trm $ node diagramB
      return' verbose $ Tree QT.DisjF (DTTdB.Judgment sig ctx (DTTdB.Disj termA' termB') DTTdB.Type) [diagramA,diagramB]
    UDTTdB.Unpack termP termL termM termN -> do
      diagramL <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termL
      let termL' = DTTdB.trm $ node diagramL
          typeL' = DTTdB.typ $ node diagramL
      guard $ case typeL' of (DTTdB.Disj _ _) -> True; _ -> False
      let (DTTdB.Disj termA termB) = typeL'
      diagramP <- typeCheck' $ UDTTdB.Judgment sig ctx termP (DTTdB.Pi (DTTdB.Disj termA termB) DTTdB.Type)
      let termP' = DTTdB.trm $ node diagramP
          termPL = DTTdB.betaReduce $ DTTdB.App termP' termL'
          termPM = DTTdB.betaReduce $ DTTdB.App (DTTdB.shiftIndices termP'  1 0) (DTTdB.Iota DTTdB.Fst (DTTdB.Var 0))
          termPN = DTTdB.betaReduce $ DTTdB.App (DTTdB.shiftIndices termP'  1 0) (DTTdB.Iota DTTdB.Snd (DTTdB.Var 0))
      diagramM <- typeCheck' $ UDTTdB.Judgment sig ctx termM (DTTdB.Pi termA termPM)
      diagramN <- typeCheck' $ UDTTdB.Judgment sig ctx termN (DTTdB.Pi termB termPN)
      let termM' = DTTdB.trm $ node diagramM
          termN' = DTTdB.trm $ node diagramN
      return' verbose $ Tree QT.DisjE (DTTdB.Judgment sig ctx (DTTdB.Unpack termP' termL' termM' termN') termPL) [diagramL,diagramP,diagramM,diagramN]
    UDTTdB.Bot -> return' verbose $ Tree QT.BotF (DTTdB.Judgment sig ctx DTTdB.Bot DTTdB.Type) []
    UDTTdB.Top -> return' verbose $ Tree QT.TopF (DTTdB.Judgment sig ctx DTTdB.Top DTTdB.Type) []
    UDTTdB.Unit -> return' verbose $ Tree QT.TopI (DTTdB.Judgment sig ctx DTTdB.Unit DTTdB.Top) []
    UDTTdB.Entity -> return' verbose $ Tree QT.EnumF (DTTdB.Judgment sig ctx DTTdB.Entity DTTdB.Type) []
    --ToDo: add DTTdB.Case
    UDTTdB.Eq termA termM termN -> do
      diagramA <- typeCheck' $ UDTTdB.Judgment sig ctx termA DTTdB.Type
      let termA' = DTTdB.trm $ node diagramA
      diagramM <- typeCheck' $ UDTTdB.Judgment sig ctx termM termA'
      let termM' = DTTdB.trm $ node diagramM
      diagramN <- typeCheck' $ UDTTdB.Judgment sig ctx termN termA'
      let termN' = DTTdB.trm $ node diagramN
      return' verbose $ Tree QT.IqF (DTTdB.Judgment sig ctx (DTTdB.Eq termA' termM' termN') DTTdB.Type) [diagramA,diagramM,diagramN]
    UDTTdB.Refl termA termM -> do
      diagramA <- typeCheck' $ UDTTdB.Judgment sig ctx termA DTTdB.Type
      let termA' = DTTdB.trm $ node diagramA
      diagramM <- typeCheck' $ UDTTdB.Judgment sig ctx termM termA'
      let termM' = DTTdB.trm $ node diagramM
      return' verbose $ Tree QT.IqI (DTTdB.Judgment sig ctx (DTTdB.Refl termA' termM') (DTTdB.Eq termA' termM' termM')) [diagramA, diagramM]
    UDTTdB.Idpeel termP termE termR -> do
      diagramE <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx termE
      let termE' = DTTdB.trm $ node diagramE
          typeE' = DTTdB.typ $ node diagramE
      guard $ case typeE' of (DTTdB.Eq _ _ _) -> True; _ -> False
      let (DTTdB.Eq typeA termM termN) = typeE'
      diagramP <- typeCheck' $ UDTTdB.Judgment sig ctx termP (DTTdB.Pi typeA (DTTdB.Pi typeA (DTTdB.Pi (DTTdB.Eq typeA (DTTdB.Var 1) (DTTdB.Var 0)) DTTdB.Type)))
      let termP' = DTTdB.trm $ node diagramP
          typePxxr = DTTdB.betaReduce $ DTTdB.Pi typeA $ DTTdB.App (DTTdB.App (DTTdB.App termP' (DTTdB.Var 0)) (DTTdB.Var 0)) (DTTdB.Refl typeA (DTTdB.Var 0))
      diagramR <- typeCheck' $ UDTTdB.Judgment sig ctx termR typePxxr
      let termR' = DTTdB.trm $ node diagramR
          typePMNE = (DTTdB.App (DTTdB.App (DTTdB.App termP' termM) termN) termE')
          typeP'' = DTTdB.betaReduce typePMNE
          termIdPeel = DTTdB.Idpeel termP' termE' termR'
          diagramCONV = Tree QT.IqE (DTTdB.Judgment sig ctx termIdPeel typePMNE) [diagramE,diagramP,diagramR]
      return' verbose $ Tree QT.Conv (DTTdB.Judgment sig ctx termIdPeel typeP'') [diagramCONV]
    UDTTdB.Nat -> return' verbose $ Tree QT.NatF (DTTdB.Judgment sig ctx DTTdB.Nat DTTdB.Type) []
    UDTTdB.Zero -> return' verbose $ Tree QT.NatI (DTTdB.Judgment sig ctx DTTdB.Zero DTTdB.Nat) []
    UDTTdB.Succ termN -> do
      diagramN <- typeCheck' $ UDTTdB.Judgment sig ctx termN DTTdB.Nat
      let termN' = DTTdB.trm $ node diagramN
      return' verbose $ Tree QT.NatI (DTTdB.Judgment sig ctx (DTTdB.Succ termN') DTTdB.Nat) [diagramN]
    -- UDTTdB.Natrec termP termN termE termF -> do
    --ToDo: add UDTTdB.Natrec
    --UDTTdB.Asp termA -> do  -- | Underspecified term
    --  diagramA <- typeCheck' $ UDTTdB.Judgment sig ctx termA DTTdB.Type
    --  let termA' = DTTdB.trm $ node diagramA
    --      psq = DTTdB.ProofSearchQuery sig ctx termA'
    --  when verbose $ lift $ do
    --                        T.hPutStr S.stderr "Resoving anaphora/presupposition: "
    --                        T.hPutStrLn S.stderr $ toText $ DTTwN.fromDeBruijnProofSearchQuery psq
    --  diagramQ <- prover psq
      --lift $ T.putStrLn $ T.concat ["Proof search launched: ", toText psq]
    --  return diagramQ
    UDTTdB.Asp termA termB -> do  -- | Underspecified type 
      diagramA <- typeCheck' $ UDTTdB.Judgment sig ctx termA DTTdB.Type
      let termA' = DTTdB.trm $ node diagramA
          psq = DTTdB.ProofSearchQuery sig ctx termA'
      when verbose $ lift $ do
                              T.hPutStr S.stderr "Resolving anaphora/presupposition: "
                              T.hPutStrLn S.stderr $ toText $ DTTwN.fromDeBruijnProofSearchQuery psq
      diagramQ <- prover psq
      when verbose $ lift $ do
                              T.hPutStr S.stderr "Antecedent found: "
                              T.hPutStrLn S.stderr $ toText $ DTTwN.fromDeBruijnJudgment $ node diagramQ
       --lift $ T.putStrLn $ toText psq
      let termM = UDTTdB.toUDTT $ DTTdB.trm $ node diagramQ
          termB' = UDTTdB.betaReduce $ UDTTdB.shiftIndices (UDTTdB.subst termB (UDTTdB.shiftIndices termM 1 0) 0) (-1) 0
      typeCheck' $ UDTTdB.Judgment sig ctx termB' DTTdB.Type
    UDTTdB.Ann termM typeA -> 
      typeCheck' $ UDTTdB.Judgment sig ctx termM typeA 
    -- | When type inference fails
    termM -> do
             let msg = T.concat [toText termM, " is not an inferable term."]
             when verbose $ lift $ T.hPutStrLn S.stderr msg
             fail $ T.unpack msg

-- | The default type checker for UDTT
typeCheck :: QT.TypeChecker -- | QT.Prover -> Bool -> UDTTdB.Judgment -> ListT IO TypeCheckResult
typeCheck prover verbose tcq@(UDTTdB.Judgment sig ctx trm typ) = do
  let typeCheck' = typeCheck prover verbose
      typeInfer' = typeInfer prover verbose
  when verbose $ lift $ do
                        T.hPutStr S.stderr "query: "
                        T.hPutStrLn S.stderr $ toText $ UDTTwN.fromDeBruijnJudgment tcq
  case (trm,typ) of -- sig:Signature, ctx:Context, trm:Preterm DTT, typ:Preterm DTT
    (UDTTdB.Lam termM, DTTdB.Pi termA termB) -> do
      diagramA <- typeCheck' $ UDTTdB.Judgment sig ctx (UDTTdB.toUDTT termA) DTTdB.Type
      let termA' = DTTdB.trm $ node diagramA
      diagramM <- typeCheck' $ UDTTdB.Judgment sig (termA':ctx) termM termB
      let termM' = DTTdB.trm $ node diagramM
          termB' = DTTdB.typ $ node diagramM
      return' verbose $ Tree QT.PiI (DTTdB.Judgment sig ctx (DTTdB.Lam termM') (DTTdB.Pi termA' termB')) [diagramA, diagramM]
    (UDTTdB.Pair termM termN, DTTdB.Sigma termA termB) -> do
      diagramM <- typeCheck' $ UDTTdB.Judgment sig ctx termM termA
      let termM' = DTTdB.trm $ node diagramM
          termA' = DTTdB.typ $ node diagramM
          termB' = DTTdB.betaReduce $ DTTdB.shiftIndices (DTTdB.subst termB (DTTdB.shiftIndices termM' 1 0) 0) (-1) 0
      diagramN <- typeCheck' $ UDTTdB.Judgment sig ctx termN termB'
      let termN' = DTTdB.trm $ node diagramN
      return' verbose $ Tree QT.SigmaE (DTTdB.Judgment sig ctx (DTTdB.Pair termM' termN') (DTTdB.Sigma termA' termB')) [diagramM,diagramN]
    (UDTTdB.Iota UDTTdB.Fst termM, DTTdB.Disj termA termB) -> do
      diagramM <- typeCheck' $ UDTTdB.Judgment sig ctx termM termA
      let termM' = DTTdB.trm $ node diagramM
          termA' = DTTdB.typ $ node diagramM
      return' verbose $ Tree QT.DisjI (DTTdB.Judgment sig ctx (DTTdB.Iota DTTdB.Fst termM') (DTTdB.Disj termA' termB)) [diagramM]
    (UDTTdB.Iota UDTTdB.Snd termN, DTTdB.Disj termA termB) -> do
      diagramN <- typeCheck' $ UDTTdB.Judgment sig ctx termN termB
      let termN' = DTTdB.trm $ node diagramN
          termB' = DTTdB.typ $ node diagramN
      return' verbose $ Tree QT.DisjI (DTTdB.Judgment sig ctx (DTTdB.Iota DTTdB.Snd termN') (DTTdB.Disj termA termB')) [diagramN]
    _ -> do
      diagramM <- typeInfer' $ UDTTdB.TypeInferQuery sig ctx trm
      let termA' = DTTdB.typ $ node diagramM
      guard $ termA' == typ
      return diagramM

return' :: Bool -> QT.DTTProofDiagram -> ListT IO QT.DTTProofDiagram
return' verbose tir = do
  when verbose $ lift $ do
    T.hPutStr S.stderr "return: "
    T.hPutStrLn S.stderr $ toText $ DTTwN.fromDeBruijnJudgment $ node tir
  return tir
