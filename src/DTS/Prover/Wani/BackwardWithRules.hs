{-# LANGUAGE OverloadedStrings #-}
module DTS.Prover.Wani.BackwardWithRules
(
  -- * deduce
  deduce,
  deduce'
) where

import qualified DTS.DTTdeBruijn as DdB   -- DTT
import qualified DTS.UDTTdeBruijn as UDdB
import qualified DTS.Prover.Wani.Arrowterm as A -- Aterm
import qualified DTS.Prover.Wani.BackwardRules as BR
import qualified Interface.Tree as UDT
import qualified DTS.QueryTypes as QT

import qualified DTS.Prover.Wani.WaniBase as WB 
import qualified DTS.Prover.Wani.Forward as F

import qualified Data.Text.Lazy as T 
import qualified Data.List as L 
import qualified Debug.Trace as D
import qualified Data.Maybe as M

import qualified Data.Time.Clock as Time

import Control.Concurrent
import Control.Concurrent.Async
import Data.IORef
import qualified Data.List as L

debugLog :: WB.Goal -> WB.Depth -> WB.Setting -> T.Text -> a -> a
debugLog (WB.Goal sig var maybeTerm proofTypes) depth setting = 
  WB.debugLogWithTerm (sig,var) (maybe (A.Conclusion $ DdB.Con $T.pack "?") id maybeTerm) (head proofTypes) depth setting

-- | to be updated
-- | sortSubGoalSets
-- | summary : Rank subgoalsets to reduce computation time
sortSubGoalSets :: IO [WB.SubGoalSet] -> IO [WB.SubGoalSet]
sortSubGoalSets = id

-- | ruleResultToSubGoalsets
-- | summary : Extract available subgoalsets and prepare debug output
ruleResultToSubGoalsets :: WB.Depth -> Bool -> IO [([WB.SubGoalSet],T.Text)] -> IO [WB.SubGoalSet]
ruleResultToSubGoalsets depth debugEnabled ruleResultsIO = ruleResultsIO >>= \ruleResults ->
  let 
    (nullsubgoalsets,notNullSubGoalsets) = L.partition (null .fst ) ruleResults 
    f = concatMap fst
    subgoalsets = 
        (
          if debugEnabled 
            then D.trace (
              (concatMap (\(_,msg) -> if T.null msg then [] else (concat [(L.replicate (2*depth) ' '),(show depth)," ",T.unpack msg])) nullsubgoalsets) ++ 
              (unlines $map (\set -> concat [L.replicate (2*depth) ' ',show depth,"-acceptable ",show set]) notNullSubGoalsets)) f   
            else f
        )
        notNullSubGoalsets
  in -- | summary : Reconfigure subgoals so that there is only one type in the arrowType section
    return $ concatMap
        (\(WB.SubGoalSet rule maybeTree subgoals' downside) ->
          let 
            subgoalsLst = 
              sequence $ map
                (\(WB.SubGoal(WB.Goal sig var justTerm arrowTypes) substLst clue allProofPolicy) -> 
                  map
                  (\arrowType ->
                    WB.SubGoal
                      (WB.Goal sig var (M.maybe M.Nothing (M.Just . A.betaReduce . A.arrowNotat) justTerm) [(A.betaReduce . A.arrowNotat) arrowType]) 
                      substLst
                      clue
                      allProofPolicy
                  )
                  arrowTypes
                )
                subgoals'
          in map (\subgoals -> WB.SubGoalSet rule maybeTree subgoals downside) subgoalsLst
        )
        subgoalsets

constructResultWithResultsets :: QT.DTTrule -> (M.Maybe (UDT.Tree QT.DTTrule A.AJudgment)) -> [[WB.Result]] -> (A.AJudgment,WB.SubstLst)  -> WB.Setting -> WB.Result -> WB.Result
constructResultWithResultsets rule maybeTree resultsets dSide setting resultDef = 
  let 
    constructResultWithResultset ((A.AJudgment sig var aTerm aType),substLstForDside) resultset = 
        let resultBase = foldl WB.mergeResult resultDef resultset
            downside = 
              let gijiGoal = (WB.Goal sig var (M.Just aTerm) [aType])
                  resultsLen = length resultset
                  WB.Goal _ _ (M.Just aTerm') [aType'] =  {--D.trace ("gijigoal : "++(show gijiGoal)++ " resultset "++(show resultset) ++ " bound "++(show $A.varsInaTerm aType)) $ --} maybe gijiGoal id $
                        snd $
                            foldl
                            (\(targetId,maybeGoal') (WB.SubstSet lst target num) -> --D.trace ("maybeGoal "++(show maybeGoal') ++ " / " ++ " targetId:" ++ (show targetId) ++ " "++ (show $ WB.SubstSet lst target num) ++ (show maybeTree)) $
                                maybe
                                (targetId-1,M.Nothing)
                                (\goal' -> (
                                  targetId-1, 
                                  if resultsLen > num then  updateGoalWithAntecedent (WB.SubstSet lst target num) ((reverse resultset) !! num) setting (targetId,goal') else (D.trace ("error in constructResultWithResultset : num-" ++ (show num) ++ " resulstset "++(show resultset)) M.Nothing)
                                  )
                                )
                                maybeGoal'
                            )
                            (-1, M.Just gijiGoal)
                            (reverse $ L.sortOn (\(WB.SubstSet _ _ num) -> num) substLstForDside)
              in A.AJudgment sig var aTerm' aType'
            trees = map (head . WB.trees) resultset
            tree = UDT.Tree rule downside (maybe trees (\tree -> tree:trees) maybeTree)
        in resultBase{WB.trees = [tree]}
    resultsets' = map (constructResultWithResultset dSide) resultsets
  in foldl WB.mergeResult resultDef resultsets'

updateGoalWithAntecedent :: WB.SubstSet -> WB.Result -> WB.Setting -> (Int,WB.Goal) -> M.Maybe WB.Goal
updateGoalWithAntecedent (WB.SubstSet _ before _) result setting (targetId,(WB.Goal sig var maybeTerm arrowTypes))
  | targetId > (-1) = M.Nothing
  | ((length (WB.trees result)) > 1) = M.Nothing
  | otherwise = 
      let resultDownSide = A.downSide' (head (WB.trees result))
          envDiff =  A.contextLen (sig,var) - A.contextLen (A.envfromAJudgment resultDownSide)
          after = A.termfromAJudgment $ A.downSide' (head (WB.trees result))
          arrowTypes' =  map (\arrowType -> A.betaReduce $ A.arrowSubstShifted arrowType after envDiff before) arrowTypes
          maybeTerm' = maybe M.Nothing (\term -> M.Just (A.betaReduce $ A.arrowSubstShifted term after envDiff before)) maybeTerm
      in M.Just $ WB.Goal sig var maybeTerm' arrowTypes'

-- | subgoalToGoalWithAntecedents
-- | input : 
-- |   results : 1 dummy + antecedents (ex : [result for 2nd subgoal,result for the 1st subgoal,resultDef])
-- |   goal : WB.Goal with var -2 replacing the proof term of the leftmost subgoal and var -3 replacing the proof term of the second left subgoal ...
subgoalToGoalWithAntecedents :: [WB.Result] ->  WB.SubGoal-> WB.Depth -> WB.Setting -> M.Maybe WB.Goal
-- subgoalToGoalWithAntecedents [resultDef] (WB.SubGoal goal _ _ _) setting = M.Just goal
subgoalToGoalWithAntecedents [] (WB.SubGoal goal _ _ _) _ setting = M.Nothing
subgoalToGoalWithAntecedents results (WB.SubGoal goal substLst (pos,res) _) depth setting = -- D.trace ("subgoalToGoalWithAntecedents results:" ++ (show results) ++ " / goal:" ++ (show goal) ++ "clue :" ++ (show (pos,res))) $ 
  let myId = -1 -- negate $ (1 + length results)
      goalWithClue = 
        maybe
          (M.Just goal)
          (\clueWithResult -> 
            case goal of
              WB.Goal sig var M.Nothing proofTypes -> (let newGoal = WB.Goal sig var (M.Just clueWithResult) proofTypes in (if depth < WB.debug setting then debugLog newGoal depth setting (T.pack ("update" ++ (show goal) ++  " with clue " ++ (show (pos,res)) ++ " : ")) else id) (M.Just newGoal)) 
              WB.Goal sig var _ proofTypes -> (if depth < WB.debug setting then D.trace ("it already has a term so I won't update the term with clue") else id) (M.Just goal)
          )
          res
      resultsLen = length results
  in snd $
      foldl
      (\(targetId,maybeGoal') (WB.SubstSet lst target num) -> -- D.trace ("maybeGoal "++(show maybeGoal') ++ " / " ++ (show $ WB.SubstSet lst target num)) $
          maybe
          (targetId-1,M.Nothing)
          (\goal' -> (
            targetId-1, 
            if resultsLen > num then  updateGoalWithAntecedent (WB.SubstSet lst target num) (results !! num) setting (targetId,goal') else (D.trace "error in subgoalToGoalWithAntecedents" M.Nothing)
            )
          )
          maybeGoal'
      )
      (-1, goalWithClue)
      (reverse $ L.sortOn (\(WB.SubstSet _ _ num) -> num) substLst)

applyAllProofPolicy :: WB.AllProofPolicy -> Bool -> Bool
applyAllProofPolicy WB.Inherit parentAllProof = parentAllProof
applyAllProofPolicy WB.AllProof _ = True
applyAllProofPolicy WB.OneProof _ = False

-- | deduceWithSubGoalset
-- | summary : search or check proof terms for a type in input `[WB.SubGoalSet]`
-- |
-- | 1. prepare debug output
-- | 2. 

deduceWithSubGoalset :: WB.SubGoalSet -> WB.Depth -> WB.Setting -> WB.Result -> IO WB.Result
deduceWithSubGoalset (WB.SubGoalSet rule maybeTree subgoals dSide) depth setting resultDef = 
    --deduceWithAntecedentsAndSubGoal :: Subgoal -> [WB.Result] -> IO [[WB.Result]]
    let deduceWithAntecedentsAndSubGoal subgoal results= 
            case subgoalToGoalWithAntecedents results subgoal depth setting of
                M.Just goal -> 
                    let disjUsed = if rule /= QT.DisjE then [] else (maybe [] (\tree -> [A.typefromAJudgment $ A.downSide' tree]) maybeTree)
                        enumUsed = if rule /= QT.EnumE then [] else (maybe [] (\tree -> [A.typefromAJudgment $ A.downSide' tree]) maybeTree)
                        setting' = setting{WB.sStatus = (WB.sStatus setting){WB.usedDisJoint = disjUsed++(WB.usedDisJoint$WB.sStatus setting)}{WB.usedEnum = enumUsed++(WB.usedEnum$WB.sStatus setting),WB.allProof = applyAllProofPolicy (WB.allProofPolicyFromSubGoal subgoal) (WB.allProof $ WB.sStatus setting)}}
                    in 
                    deduce' goal depth setting' >>= \newResult -> return (map (\tree -> (newResult{WB.trees = [tree]}):results)
                                              (L.nub $ 
                            filter
                                (\tree -> 
                                    case A.termfromAJudgment $ A.downSide' tree of 
                                        A.ArrowUnpack l p (A.ArrowLam m) (A.ArrowLam n) -> (0 `elem` (A.varsInaTerm m)) && (0 `elem` (A.varsInaTerm n))
                                        aterm' -> True
                                ) 
                                (WB.trees newResult)
                          ))
                M.Nothing -> return []
        -- deduceWithAntecedentsetAndSubGoal :: IO [[WB.Result]] -> Subgoal -> IO [[WB.Result]]
        deduceWithAntecedentsetAndSubGoal resultsetIOs subgoal = resultsetIOs >>= \resultset -> foldMap (deduceWithAntecedentsAndSubGoal subgoal) resultset
        resultsetIO = (if depth < WB.debug setting then (D.trace (L.replicate (2*depth) ' ' ++ "with " ++ (show rule) ++ ", want to prove "  ++ (show subgoals)) ) else id) $
            foldl deduceWithAntecedentsetAndSubGoal (return [[resultDef]]) subgoals >>= \resultset' -> return (map (reverse . init) resultset')
    in 
      resultsetIO >>= \resultset -> return $ constructResultWithResultsets rule maybeTree resultset dSide setting resultDef

-- | deduceWithSubGoalsets
-- | summary : search or check proof terms for a type in input `[WB.SubGoalSet]`
-- | 
-- | detail :
-- | 1. No need for check depth
-- | 2. check if allProof is needed
-- | 3. execute `deduceWithSubGoalset` for each subgoalset
-- | 4. leave only the result matches the target.

deduceWithSubGoalsets :: [WB.SubGoalSet] -> WB.Depth -> WB.Setting -> WB.Result -> M.Maybe A.Arrowterm -> A.Arrowterm -> IO WB.Result
deduceWithSubGoalsets subgoalsets depth setting resultDef justTerm arrowType = 
  if WB.enableConcurrent setting 
    then deduceWithSubGoalsetsConcurrent subgoalsets depth setting resultDef justTerm arrowType
    else deduceWithSubGoalsetsSequential subgoalsets depth setting resultDef justTerm arrowType

-- `arrowNotat` and `betaReduce` are performed uniformly here, so a rule need
-- not normalize what it builds.  A goal that needs a single proof must stop on
-- this, not on any tree: a subgoalset may yield only trees of a wrong type
-- (piElim with a wrong argument), and stopping on them skips the rest.
provesGoal :: M.Maybe A.Arrowterm -> A.Arrowterm -> UDT.Tree QT.DTTrule A.AJudgment -> Bool
provesGoal justTerm arrowType tree =
  let A.AJudgment _ _ term' type' = A.downSide' tree
  in maybe True (\term -> (A.arrowNotat . A.betaReduce) term' == (A.arrowNotat . A.betaReduce) term) justTerm
     && (A.arrowNotat . A.betaReduce) type' == (A.arrowNotat . A.betaReduce) arrowType

deduceWithSubGoalsetsSequential :: [WB.SubGoalSet] -> WB.Depth -> WB.Setting -> WB.Result -> M.Maybe A.Arrowterm -> A.Arrowterm -> IO WB.Result
deduceWithSubGoalsetsSequential subgoalsets depth setting resultDef justTerm arrowType = 
    (foldl
        (\rsIO subgoalset -> 
          rsIO >>= \rs ->
            if (WB.allProof (WB.sStatus setting)) || not (any (provesGoal justTerm arrowType) $ WB.trees rs)
                then 
                  (deduceWithSubGoalset subgoalset depth setting{WB.sStatus = (WB.mergeStatus (WB.rStatus rs) WB.statusDef){WB.allProof = WB.allProof $ WB.sStatus setting}} resultDef)
                    >>= \result -> return $ WB.mergeResult rs result
                else return rs
        )
        (return resultDef)
        subgoalsets
    ) >>= \result' -> return $ result'{WB.rStatus = (WB.rStatus result'){WB.deduceNgLst = WB.deduceNgLst$WB.sStatus setting}}{WB.trees = filter (provesGoal justTerm arrowType) $ L.nub$ WB.trees result'}

deduceWithSubGoalsetsConcurrent :: [WB.SubGoalSet] -> WB.Depth -> WB.Setting -> WB.Result -> M.Maybe A.Arrowterm -> A.Arrowterm -> IO WB.Result
deduceWithSubGoalsetsConcurrent subgoalsets depth setting resultDef justTerm arrowType = 
    newIORef False >>= \stopRef ->
    newIORef resultDef >>= \resultRef ->

    let worker subgoalset = readIORef stopRef >>= \stop ->
          if (stop && (not $ WB.allProof (WB.sStatus setting))) then pure () else
              readIORef resultRef >>= \current ->  (deduceWithSubGoalset subgoalset depth setting{WB.sStatus = (WB.mergeStatus (WB.rStatus current) WB.statusDef){WB.allProof = WB.allProof $ WB.sStatus setting}} resultDef)
                >>= \result ->
                  atomicModifyIORef' resultRef (\rs ->
                    let merged = WB.mergeResult rs result
                        stop'  = any (provesGoal justTerm arrowType) (WB.trees result)
                    in (merged, stop')
                  )
                  >>= \stop' ->
                    if stop'
                      then writeIORef stopRef True
                      else pure ()
    in mapConcurrently_ worker subgoalsets >>
      readIORef resultRef >>= \result' ->
        let
          trees = filter (provesGoal justTerm arrowType) (L.nub $ WB.trees result')
        in pure $ result'{ WB.rStatus =(WB.rStatus result'){ WB.deduceNgLst = WB.deduceNgLst $ WB.sStatus setting }, WB.trees = trees}

-- | deduce'
-- | summary : search or check proof terms for a type in input `goal`
-- | 
-- | detail :
-- | 1. Check depth
-- | 2. Assert that there is only one type to prove
-- | 3. Check `deduceNgLst` (which is updated with context-types pair targeted in shallow nodes)
-- | 4. Check `failedlst` (which is updated with context-term-types tuple which are targeted in shallow nodes or failed before)
-- | 5. If typecheck with specific proof terms (Bot, Type or Kind) is needed, return result without rule adoption
-- | 6. If deduce with specific proof type(Kind) is needed, return result without rule adoption
-- | 7. Find subgoalsets with rules
-- | 8. Perform deduce recursion on subgoalsets
-- | 9. Restore deduceNgLst to that passed as input
-- | 10. If typecheck failed, update `failedlst` with context-term-types tuple.
deduce':: WB.Goal -> WB.Depth -> WB.Setting -> IO WB.Result
deduce' goal depth setting
  | depth > WB.maxdepth setting =
      return $ debugLog goal depth setting "depth @ deduce : " WB.resultDef{WB.errMsg = "depth @ deduce",WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}} -- Set `B.rStatus` to update the maximum depth used.
  | (let WB.Goal _ _ _ typeLst = goal in length typeLst /= 1) =
      return $ debugLog goal depth setting "typeLst has 0 or more than 2 elements : " WB.resultDef{WB.errMsg = "typeLst has 0 or more than 2 elements.",WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
  | maybe (let WB.Goal sig var term [arrowType] = goal in any (\(con,aType) -> A.contextLen (sig,var) == (A.contextLen con) && A.sameCon (sig,var) con && A.sameTerm ((sig,var),arrowType) (con,aType)) (WB.deduceNgLst (WB.sStatus setting))) (\arrowTerm -> False) (WB.termFromGoal goal) = 
      return $ debugLog goal depth setting (T.concat ["avoidloop(ng) : ",(T.pack $ show (WB.deduceNgLst (WB.sStatus setting)))]) WB.resultDef{WB.errMsg = "avoid loop.",WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
  | maybe False (\arrowTerm -> let WB.Goal sig var _ [arrowType] = goal in any (\(con,aType,aTerm) -> A.contextLen (sig,var) == (A.contextLen con) && A.sameCon (sig,var) con && A.sameTerm ((sig,var),arrowType) (con,aType) && A.sameTerm ((sig,var),arrowTerm) (con,aTerm)) (WB.failedlst (WB.sStatus setting))) (WB.termFromGoal goal) = 
      return $ debugLog goal depth setting (T.concat ["avoidloop(failed) : ",(T.pack $ show (WB.failedlst (WB.sStatus setting)))]) WB.resultDef{WB.errMsg = "avoid loop.",WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
  | otherwise =
      Time.getCurrentTime >>= \currentTime ->
        if maybe False (\timeLimit -> timeLimit < currentTime) (WB.timeLimit setting)
        then
          return $ debugLog goal depth setting (T.concat ["timelimit : ",(T.pack $ show (WB.failedlst (WB.sStatus setting)))]) WB.resultDef{WB.errMsg = "time limit",WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
        else
          let 
            WB.Goal sig var justTerm [arrowType] = debugLog goal depth setting "current goal : " goal
            enumEnabled = WB.enableEnum setting
            top = (A.ArrowEnum (A.EnumLabel "top") [(A.Const "unit")])
          in 
            case justTerm of
              M.Just (A.ArrowEnum (A.EnumLabel "bot") []) ->
                if arrowType == A.aType && WB.falsum setting
                  then return $ WB.resultDef{WB.trees = [UDT.Tree QT.BotF (A.AJudgment sig var (A.ArrowEnum (A.EnumLabel "bot") []) arrowType) []],WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}} -- if `B.falsum` is true, the type for `false` is `type`.
                  else return $ WB.resultDef{WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
              M.Just (A.ArrowEnum (A.EnumLabel "top") [(A.Const "unit")]) ->
                if arrowType == A.aType
                  then return $ WB.resultDef{WB.trees = [UDT.Tree QT.TopF (A.AJudgment sig var (A.ArrowEnum (A.EnumLabel "top") [(A.Const "unit")]) arrowType) []],WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
                  else return $ WB.resultDef{WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
              M.Just (A.Conclusion DdB.Type) ->
                if arrowType == A.Conclusion DdB.Kind
                  then return $ WB.resultDef{WB.trees = [UDT.Tree QT.Con (A.AJudgment sig var (A.Conclusion DdB.Type) arrowType) []],WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
                  else return $ WB.resultDef{WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
              M.Just (A.Conclusion DdB.Kind) ->
                return $ WB.debugLogWithTerm (sig,var) (A.Conclusion DdB.Kind) arrowType depth setting "kind cannot be a term."  WB.resultDef{WB.rStatus = WB.mergeStatus (WB.sStatus setting) WB.statusDef{WB.usedMaxDepth = depth}}
              _ -> -- M.Nothing or M.Just term
                let subgoalsetsIO = sortSubGoalSets $ (ruleResultToSubGoalsets depth $ depth < WB.debug setting) $ sequence $ 
                      map
                        (\ruleLabel -> BR.rule ruleLabel goal setting)
                        ( -- Because of `sortSubGoalSets`, there is no need to care about rule order. (Before `sortSubGoalSets`, The stronger the rule, the later to be set. For example, `dne` can be used for any term, thus turning the execution later. This setting takes effect in combination with the rounding up of proof search using `B.allProof`.)
                          [BR.PiForm]
                          ++ (if arrowType /= (A.Conclusion DdB.Kind) then [BR.SigmaForm,BR.EqForm,BR.Membership,BR.AskOracle,BR.PiIntro,BR.SigmaIntro,BR.PiElim,BR.TopIntro,BR.DisjIntro,BR.DisjForm,BR.EnumForm,BR.EnumIntro] else [])
                          ++ {--D.trace ((show depth) ++ " disjEnum " ++ (show $ (length (WB.usedDisJoint $WB.sStatus setting)) + (length (WB.usedEnum $WB.sStatus setting)) >= ((depth `div` 2))) ++(show (length (WB.usedDisJoint $WB.sStatus setting))) ++ " " ++(show (length (WB.usedEnum $WB.sStatus setting)))) --} [rule | rule <- BR.DisjElim:(if enumEnabled then [BR.EnumElim] else []), (length (WB.usedDisJoint $WB.sStatus setting)) + (length (WB.usedEnum $WB.sStatus setting))  >= (depth `div` 2) - 1] -- piI + disjE ( (p + q) + r -> p + (q + r)) / piE + disjE 
                          ++ [BR.Dne | arrowType /= (A.ArrowEnum (A.EnumLabel "bot") []) && WB.mode setting == WB.WithDNE && (arrowType /= (A.Conclusion DdB.Kind))]
                          ++ [BR.Efq | arrowType /= (A.ArrowEnum (A.EnumLabel "bot") []) && WB.mode setting == WB.WithEFQ && (arrowType /= (A.Conclusion DdB.Kind))]
                        )
                    resultIO = 
                        let resultDef = -- update `deduceNgLst` and `failedlst` to be used in deeper search
                                WB.resultDef{WB.rStatus = WB.mergeStatus (WB.sStatus setting) (WB.statusDef{WB.usedMaxDepth = depth,WB.deduceNgLst = ((sig,var),arrowType) : (WB.deduceNgLst $WB.sStatus setting),WB.failedlst = maybe (WB.failedlst $WB.sStatus setting) (\arrowTerm -> (((sig,var),arrowTerm,arrowType) : (WB.failedlst $WB.sStatus setting))) justTerm})} -- Currently, `arrowType` proof search is performed under environment `con`, and to prevent infinite loops, it is set to round up when `arrowType` proof search is needed under environment `con`(★).
                        in subgoalsetsIO >>= \subgoalsets -> deduceWithSubGoalsets subgoalsets (depth+1) setting resultDef justTerm arrowType
                in resultIO >>= \result ->
                  if null (WB.trees result)
                    then
                      return $ (if depth < WB.debug setting then WB.debugLog (sig,var) arrowType depth setting "deduce failed " else id) result{WB.rStatus = (WB.rStatus result){WB.failedlst = maybe (WB.failedlst $WB.sStatus setting) (\arrowTerm -> (((sig,var),arrowTerm,arrowType) : (WB.failedlst $WB.sStatus setting))) justTerm}}
                    else
                      return $ (if depth < WB.debug setting then D.trace (L.replicate (2*depth) ' ' ++  show depth ++ " deduced:  " ++ show (map A.downSide' (WB.trees result))) else id) result

-- | deduce
-- | summary : deduce' wrapper
deduce :: WB.DeduceRule
deduce sig var arrowType depth setting = 
  deduce' (WB.Goal sig var M.Nothing [arrowType]) depth setting
    >>= \result ->  (if depth < WB.debug setting then (D.trace ("result :" ++ (show result))) else id ) (return result) -- (if {--depth < WB.debug setting--} not (null (WB.trees result) )then (D.trace ("result :" ++ (show (map (A.downSide') $ WB.trees result)))) else D.trace "not found" ) (return result)
