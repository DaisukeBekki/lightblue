{-# LANGUAGE OverloadedStrings #-}
-- | Regression test for issue #337: Wani projects a Sigma-typed constant in the signature
-- | (sigmaForward2 in DTS.Prover.Wani.Forward), whatever its position in the signature.
module Main (main) where

import qualified DTS.DTTdeBruijn as D
import qualified DTS.QueryTypes as QT
import qualified DTS.Prover.Wani.Prove as W
import ListT (toList)
import Control.Monad (unless)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let ety = D.Pi D.Entity D.Type
      pa = D.Sigma D.Entity (D.App (D.Con "p") (D.Var 0))  -- a : (x:entity) × p(x)
      qb = D.Sigma D.Entity (D.App (D.Con "q") (D.Var 0))  -- b : (x:entity) × q(x)
      base = [("q",ety),("p",ety)]
      goalA = D.App (D.Con "p") (D.Proj D.Fst (D.Con "a"))  -- p(π1 a)
      goalB = D.App (D.Con "q") (D.Proj D.Fst (D.Con "b"))  -- q(π1 b)
      prover = W.prove' QT.defaultProofSearchSetting QT.AllProof
      cases = [ ("[b,a,q,p] ⊢ p(π1 a)", [("b",qb),("a",pa)] ++ base, goalA)
              , ("[b,a,q,p] ⊢ q(π1 b)", [("b",qb),("a",pa)] ++ base, goalB)
              , ("[a,b,q,p] ⊢ p(π1 a)", [("a",pa),("b",qb)] ++ base, goalA)
              , ("[a,b,q,p] ⊢ q(π1 b)", [("a",pa),("b",qb)] ++ base, goalB)
              ]
  results <- mapM (\(lbl, sig, g) -> do
                     ds <- toList $ prover (D.ProofSearchQuery sig [] g)
                     putStrLn $ lbl ++ ": " ++ (if null ds then "NOT FOUND" else "found")
                     return (not $ null ds)) cases
  unless (and results) exitFailure
