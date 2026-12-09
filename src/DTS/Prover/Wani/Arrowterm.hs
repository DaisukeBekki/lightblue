{-# LANGUAGE  TypeSynonymInstances, FlexibleInstances, DeriveGeneric, DeriveAnyClass  #-}

module DTS.Prover.Wani.Arrowterm
(
  Arrowterm(..),
  AJudgment(..),
  Const(..),
  EnumLabel(..),
  aVar,
  aCon,
  aType,
  aEntityName,
  dt2Arrow,
  arrow2DT,
  arrowNotat,
  a2dtJudgment,
  dt2aJudgment,
  Arrowrule(..),
  aTreeTojTree',
  jTreeToaTree',
  fromDT2A,
  SUEnv,
  AEnv,
  SAEnv,
  Context,
  contextLen,
  sameCon,
  sameTerm,
  envfromAJudgment,
  termfromAJudgment,
  typefromAJudgment,
  shiftIndices,
  arrowSubst,
  arrowSubstShifted,
  subTermTypes,
  partialSubstSetaTerm,
  ArrowSelector(..),
  downSide',
  reduce,
  subst,
  changeDownSide',
  genFreeCon,
  isFreeCon,
  canBeSame,
  canBeSame',
  termsInAppTerm,
  addLam,
  addLam',
  rmLam,
  addApp,
  thereIsVar,
  varsInaTerm,
  constsInaTerm,
  boundUpLim,
  betaReduce,
  searchType
) where

import qualified DTS.DTTdeBruijn as DdB   -- DTT
import qualified Data.Text.Lazy as T      -- text
import qualified Data.List as L           -- base
import Interface.Text ( SimpleText(..) )
import qualified Data.Bifunctor
import qualified Data.List.Split as S
import qualified Debug.Trace as D
import qualified Interface.Tree as UDT
import qualified DTS.QueryTypes as QT
import qualified Data.Maybe as M
import Data.Store (Store(..))
import qualified GHC.Generics as G

data Const = Const T.Text deriving (Eq,Show,G.Generic,Store)
data EnumLabel = EnumLabel T.Text deriving (Eq,Show,G.Generic,Store)

data ArrowSelector = ArrowFst | ArrowSnd deriving (Eq, Show, G.Generic, Store)
-- | Arrowterm
data Arrowterm =
  Conclusion DdB.Preterm -- ^ 末尾の部分
  | ArrowSigma' AEnv Arrowterm 
  | ArrowApp Arrowterm Arrowterm -- ^ App型
  | ArrowPair Arrowterm Arrowterm -- ^ Pair型
  | ArrowProj ArrowSelector Arrowterm -- ^ Proj型
  | ArrowLam Arrowterm -- ^ Lam型
  | Arrow AEnv  Arrowterm -- ^ Pi型
  | ArrowEq Arrowterm Arrowterm Arrowterm -- ^ 型 項1 項2 型
  | ArrowDisj Arrowterm Arrowterm
  | ArrowIota ArrowSelector Arrowterm
  | ArrowUnpack Arrowterm Arrowterm Arrowterm Arrowterm
  | ArrowConst EnumLabel Int Const
  | ArrowEnum EnumLabel [Const]
  | ArrowCase Arrowterm Arrowterm [Arrowterm]
  deriving (Eq, G.Generic, Store)
-- | DTT.Preterm型に変換して得たテキストを加工している
instance Show Arrowterm where
  show term  = show $ arrow2DT term -- prestr2arrowstr ((filter (/= ' ') . show . arrow2DT) term) term

allReplace :: T.Text -> [(T.Text,T.Text)] -> T.Text
allReplace base=foldr (\(from,to) str' -> T.replace from to str') base

boundUpLim :: Arrowterm -> Int
boundUpLim term =
  case (betaReduce . arrowNotat) term of
    Conclusion a -> 0
    (ArrowSigma' a b) -> minimum $ (negate (length a) + boundUpLim b): map (\(num,a') -> (-num) +  boundUpLim a') (zip [0..] a)
    (ArrowPair h t)-> minimum [boundUpLim h,boundUpLim t]
    (ArrowApp a b) -> minimum[boundUpLim a,boundUpLim b]
    (ArrowProj s p) -> boundUpLim p
    (ArrowLam p) -> -1 + boundUpLim p
    (Arrow a b) -> minimum $ (negate (length a) + boundUpLim b): map (\(num,a') -> (-num) +  boundUpLim a') (zip [0..] a)
    (ArrowEq a b t) -> minimum [boundUpLim a,boundUpLim b]
    (ArrowDisj a b) -> minimum [boundUpLim a,boundUpLim b]
    (ArrowIota _ a) -> boundUpLim a
    (ArrowUnpack a b c d) -> minimum $ map boundUpLim [a,b,c,d]
    (ArrowConst enumLabel num const) -> 0
    (ArrowEnum enumLabel constLst) -> 0
    (ArrowCase p m termLst) -> minimum $ map boundUpLim (p:(m:termLst))


-- | tP input :(u1:A)→(u2:B(u1))×C(u2,u1) output : [(6,"(u1:A)"),(17,"(u2:B(u1))"),(26,"(u2,u1)")]
treatParentheses :: String -> Char -> Char  -> [(Int,String)]
treatParentheses str l r=
  map snd $ filter (\((a,_),_)-> a /= 0) $ foldr (\ch (((num,cnt),(pl,st)) : lst) -> let num' = if ch == l then num - 1 else if ch ==  r then  num + 1 else num; in if (num == num' || (num > 0 &&num' >0)) then ((num',cnt+1),(pl,ch:st)):lst else ((num',cnt + 1),(length str - cnt,[])):((num,cnt),(pl,st)):lst) [((0,0),(0," "))] str

aVar :: Int -> Arrowterm
aVar num = Conclusion (DdB.Var num)

aCon :: T.Text -> Arrowterm
aCon txt =  Conclusion (DdB.Con txt)

aType :: Arrowterm
aType = Conclusion DdB.Type

dtToArrowSelector :: DdB.Selector -> ArrowSelector
dtToArrowSelector DdB.Fst = ArrowFst
dtToArrowSelector DdB.Snd = ArrowSnd

dtNotatSelector :: ArrowSelector -> DdB.Selector
dtNotatSelector ArrowFst = DdB.Fst
dtNotatSelector ArrowSnd = DdB.Snd

aEntityName = "Entity"

arrow2DT :: Arrowterm -> (DdB.Preterm)
arrow2DT (Conclusion a) = 
  case a of 
    DdB.Con conName -> if conName == aEntityName then DdB.Entity else a
    _ -> a
arrow2DT (ArrowSigma' [] t)= arrow2DT t
arrow2DT (ArrowSigma' (f:r) t)= arrow2DT (ArrowSigma' r (Conclusion (DdB.Sigma (arrow2DT f)  (arrow2DT t))))
arrow2DT (ArrowPair h t)= DdB.Pair (arrow2DT h) (arrow2DT t)
arrow2DT (ArrowApp a b) = DdB.App (arrow2DT a) (arrow2DT b)
arrow2DT (ArrowProj s p) = DdB.Proj (dtNotatSelector s) (arrow2DT p)
arrow2DT (ArrowLam p) = DdB.Lam (arrow2DT p)
arrow2DT (Arrow [] t) = arrow2DT t
arrow2DT (Arrow (f:r) t) = arrow2DT (Arrow r (Conclusion (DdB.Pi (arrow2DT f)  (arrow2DT t))))
arrow2DT (ArrowEq a b t) = DdB.Eq (arrow2DT a) (arrow2DT b) (arrow2DT t)
arrow2DT (ArrowDisj a b) = DdB.Disj (arrow2DT a) (arrow2DT b) 
arrow2DT (ArrowIota h t) = DdB.Iota (dtNotatSelector h) (arrow2DT t)
arrow2DT (ArrowUnpack a b c d) = DdB.Unpack (arrow2DT a) (arrow2DT b) (arrow2DT c) (arrow2DT d)
arrow2DT (ArrowConst (EnumLabel "top") 0 (Const "unit")) = DdB.Unit
arrow2DT (ArrowConst (EnumLabel label) num (Const con)) = DdB.EConst (DdB.EnumLabel label) num (DdB.Const con)
arrow2DT (ArrowEnum (EnumLabel label) conLst) = DdB.Enum (DdB.EnumLabel label) (map (\con' -> case con' of Const con -> DdB.Const con) conLst)
arrow2DT (ArrowCase p m termLst) = DdB.Case (arrow2DT p) (arrow2DT m) (map arrow2DT termLst)

thereIsVar :: Int -> Arrowterm -> Bool 
thereIsVar num aTerm= case aTerm of
  Conclusion pr -> pr == DdB.Var num
  ArrowSigma' ars ar -> 
    let arsLen = length ars
    in or $ zipWith (\num' a ->  thereIsVar (num + arsLen - num') a) [0..] (ar:ars)
  ArrowApp ar ar' -> any (thereIsVar num) [ar,ar']
  ArrowPair ar ar' -> any (thereIsVar num) [ar,ar']
  ArrowProj as ar -> thereIsVar num ar
  ArrowLam ar -> thereIsVar (num+1) ar
  Arrow ars ar -> 
    let arsLen = length ars
    in or $ zipWith (\num' a ->  thereIsVar (num + arsLen - num') a) [0..] (ar:ars)
  ArrowEq ar ar' ar2 -> any (thereIsVar num) [ar,ar',ar2]
  ArrowDisj a b -> any (thereIsVar num) [a,b]
  ArrowIota h t -> thereIsVar num t
  ArrowUnpack a b c d -> any (thereIsVar num) [a,b,c,d]
  (ArrowConst enumLabel num const) -> False
  (ArrowEnum enumLabel constLst) -> False
  (ArrowCase p m termLst) -> any (thereIsVar num) (p:(m:termLst))

varsInaTerm :: Arrowterm -> [Int]
varsInaTerm aTerm = L.nub $ varsInaTerm' 0 $arrowNotat aTerm

varsInaTerm' :: Int ->Arrowterm ->  [Int]
varsInaTerm' base aTerm = 
  case aTerm of
    Conclusion (DdB.Var num) -> [num-base]
    Conclusion _ -> []
    ArrowSigma' ars ar -> concatMap (\(num,a) -> (varsInaTerm' (base+num) a)) (zip [0..] $reverse $ ar:ars)
    ArrowApp ar ar' -> concatMap (varsInaTerm' base) [ar,ar'] 
    ArrowPair ar ar' -> concatMap (varsInaTerm' base) [ar,ar'] 
    ArrowProj as ar -> varsInaTerm' base ar
    ArrowLam ar -> varsInaTerm' (base+1) ar
    Arrow ars ar -> concatMap (\(num,a) -> varsInaTerm' (base+num) a) (zip [0..] $reverse $ ar:ars)
    ArrowEq ar ar' ar2 -> concatMap (varsInaTerm' base) [ar,ar',ar2]  
    ArrowDisj a b -> concatMap (varsInaTerm' base) [a,b]
    ArrowIota h t -> varsInaTerm' base t
    ArrowUnpack a b c d -> concatMap (varsInaTerm' base) [a,b,c,d]  -- ^ Unpack P L M N
    (ArrowConst enumLabel num const) -> []
    (ArrowEnum enumLabel constLst) -> []
    (ArrowCase p m termLst) -> concatMap (varsInaTerm' base) (p:(m:termLst))

constsInaTerm :: [((Arrowterm,Arrowterm),UDT.Tree Arrowrule AJudgment)] -> [((Arrowterm,Arrowterm),UDT.Tree Arrowrule AJudgment)] -> Arrowterm -> [(((M.Maybe Arrowterm),EnumLabel),M.Maybe (UDT.Tree Arrowrule AJudgment))]
constsInaTerm conLst fLst aTerm =
  case aTerm of
    Conclusion _ -> maybe [] (\(con,tree)-> case con of (ArrowEnum enumLabel conLst')  ->  [((M.Just aTerm,enumLabel),M.Just tree)]; other -> D.trace ("other in constsInaTerm" ++ (show other)) []) (lookup aTerm [ (a, (b, c)) | ((a, b), c) <- conLst ])
    ArrowSigma' ars ar -> L.nub $ concatMap (constsInaTerm conLst fLst) (reverse $ ar:ars)
    ArrowApp ar ar' -> L.nub $ (M.catMaybes $ map (\((f,ArrowEnum label _),tree) -> if ar == f then M.Just ((M.Just aTerm,label),M.Just tree) else M.Nothing) fLst) ++ (concatMap (constsInaTerm conLst fLst) [ar,ar'])
    ArrowPair ar ar' -> L.nub $ concatMap (constsInaTerm conLst fLst) [ar,ar']
    ArrowProj as ar -> constsInaTerm conLst fLst ar
    ArrowLam ar -> constsInaTerm conLst fLst ar
    Arrow ars ar -> L.nub $ concatMap (constsInaTerm conLst fLst) (reverse $ ar:ars)
    ArrowEq ar ar' ar2 -> L.nub $ concatMap (constsInaTerm conLst fLst) [ar,ar',ar2]
    ArrowDisj a b -> L.nub $ concatMap (constsInaTerm conLst fLst) [a,b]
    ArrowIota h t -> constsInaTerm conLst fLst t
    ArrowUnpack a b c d -> L.nub $ concatMap (constsInaTerm conLst fLst) [a,b,c,d]  -- ^ Unpack P L M N
    (ArrowConst enumLabel num const) -> [((M.Just (ArrowConst enumLabel num const),enumLabel),M.Nothing)]
    (ArrowEnum enumLabel constLst) -> []
    (ArrowCase p m termLst) -> L.nub $ concatMap (constsInaTerm conLst fLst) (p:(m:termLst))

-- | 入力された(DdB.Preterm)をArrowTermに変換する
dt2Arrow :: DdB.Preterm -> Arrowterm
dt2Arrow DdB.Type = Conclusion DdB.Type
dt2Arrow (DdB.Var i) = Conclusion $ DdB.Var i
dt2Arrow (DdB.Con i) = Conclusion $ DdB.Con i
dt2Arrow (DdB.Not i) =Arrow [dt2Arrow i] $ ArrowEnum (EnumLabel "bot") []
-- dt2Arrow (DdB.Entity) = Conclusion $ DdB.Con aEntityName
dt2Arrow (DdB.Pi h t) =
  case dt2Arrow t of
    Arrow env t' -> Arrow (env ++ [dt2Arrow h]) t'
    t' -> Arrow [dt2Arrow h] t'
dt2Arrow (DdB.Sigma h t) =
  case dt2Arrow t of
    ArrowSigma' env t' -> ArrowSigma' (env ++ [dt2Arrow h]) t'
    t' -> ArrowSigma' [dt2Arrow h] t'
dt2Arrow (DdB.App a b) =
  ArrowApp (dt2Arrow a) (dt2Arrow b)
dt2Arrow (DdB.Pair a b) =
  ArrowPair (dt2Arrow a) (dt2Arrow b)
dt2Arrow (DdB.Proj selector p) =
  ArrowProj (dtToArrowSelector selector) (dt2Arrow p)
dt2Arrow (DdB.Lam p) =
  ArrowLam (dt2Arrow p)
dt2Arrow (DdB.Eq a b t) =
  ArrowEq (dt2Arrow a) (dt2Arrow b) (dt2Arrow t)
dt2Arrow (DdB.Disj a b) = ArrowDisj (dt2Arrow a) (dt2Arrow b)
dt2Arrow (DdB.Iota h t) = ArrowIota (dtToArrowSelector h) (dt2Arrow t)
dt2Arrow (DdB.Unpack a b c d) = ArrowUnpack (dt2Arrow a) (dt2Arrow b) (dt2Arrow c) (dt2Arrow d)
dt2Arrow (DdB.Bot) = ArrowEnum (EnumLabel "bot") []
dt2Arrow (DdB.Unit) = ArrowConst (EnumLabel "top") 0 (Const "unit")
dt2Arrow (DdB.Top) = ArrowEnum (EnumLabel "top") [(Const "unit")]
dt2Arrow (DdB.Entity) = ArrowEnum (EnumLabel "entity") [(Const "dummy")]
dt2Arrow (DdB.Case p m termLst) = ArrowCase (dt2Arrow p) (dt2Arrow m) (map dt2Arrow termLst)
dt2Arrow (DdB.EConst (DdB.EnumLabel label) num (DdB.Const con)) = ArrowConst (EnumLabel label) num (Const con)
dt2Arrow (DdB.Enum (DdB.EnumLabel label) conLst) = ArrowEnum (EnumLabel label) (map (\con' -> case con' of DdB.Const con ->Const con) conLst)
dt2Arrow dt= Conclusion dt

arrowNotat :: Arrowterm -> Arrowterm
arrowNotat (Arrow [] a) = a
arrowNotat (Arrow a (Arrow b c)) = arrowNotat (Arrow (b ++ a) c)
arrowNotat (ArrowSigma' [] a) = a
arrowNotat (ArrowSigma' a (ArrowSigma' b c)) = arrowNotat (ArrowSigma' (b ++ a) c)
arrowNotat a = a

betaReduce :: Arrowterm -> Arrowterm
betaReduce aterm = case aterm of
    Conclusion t -> Conclusion t
    ArrowSigma' ars ar -> ArrowSigma' (map betaReduce ars) (betaReduce ar)
    ArrowApp ar ar' -> case betaReduce ar of 
      ArrowLam a -> betaReduce $ shiftIndices (arrowSubst a (shiftIndices ar' 1 0) (Conclusion $DdB.Var 0)) (-1) 0
      e -> ArrowApp e (betaReduce ar')
    ArrowPair ar ar' -> ArrowPair (betaReduce ar) (betaReduce ar')
    ArrowProj as ar ->  case betaReduce ar of
      ArrowPair x y -> case as of ArrowFst -> x ; ArrowSnd -> y
      e -> ArrowProj as e
    ArrowLam ar -> ArrowLam (betaReduce ar)
    Arrow ars ar -> Arrow (map betaReduce ars) (betaReduce ar)
    ArrowEq ar ar' ar2 ->  ArrowEq (betaReduce ar) (betaReduce ar') (betaReduce ar2)
    ArrowDisj a b -> ArrowDisj (betaReduce a) (betaReduce b)
    ArrowIota h t -> ArrowIota h (betaReduce t)
    ArrowUnpack p m n1 n2 -> 
      case m of
        ArrowIota ArrowFst m' -> betaReduce $ ArrowApp n1 m'
        ArrowIota ArrowSnd m' -> betaReduce $ ArrowApp n2 m'
        _ -> ArrowUnpack (betaReduce p) (betaReduce m) (betaReduce n1) (betaReduce n2)
    ArrowCase p (ArrowConst label num const) termLst -> betaReduce (termLst !! num)
    ArrowCase p c termLst ->ArrowCase (betaReduce p) (betaReduce c) (map betaReduce termLst)
    ArrowEnum a b-> aterm
    ArrowConst a b c -> aterm
--  In `fromDT2A`, I use `DdB.toDTT` and `DdB.toUDTT` and the term convert into `(DdB.Preterm)` -> `(DdB.Preterm DdB.UDTT)` -> `(DdB.Preterm)`.
--  This implementation let me using existed function, `DdB.betaReduce`.
--  `A.betaReduce` is used to format a term about an list
fromDT2A :: DdB.Preterm -> Arrowterm
fromDT2A = betaReduce . arrowNotat . dt2Arrow . DdB.betaReduce

shiftIndices :: Arrowterm -> Int -> Int -> Arrowterm
shiftIndices term d i= (arrowNotat . dt2Arrow) $ DdB.shiftIndices (arrow2DT term) d i

reduce :: Arrowterm -> Arrowterm
reduce = dt2Arrow . DdB.betaReduce . arrow2DT

type SUEnv = [(T.Text, DdB.Preterm)]
type AEnv = [Arrowterm]
type SAEnv = [(T.Text,Arrowterm)]
type Context = (SAEnv,AEnv)

contextLen :: Context -> Int
contextLen (sigCon,varCon) = length sigCon + length varCon 

{--
instance SimpleText SAEnv where
  toText sigs = toText (map (Data.Bifunctor.second (DdB.toUDTT . arrow2DT)) sigs)
--}

instance SimpleText SAEnv where
  toText sigs = undefined

data AJudgment =
  AJudgment
  SAEnv
  AEnv
  Arrowterm -- ^ term
  Arrowterm -- ^ type
    deriving (Eq,Show)

a2dtJudgment :: AJudgment -> DdB.Judgment
a2dtJudgment (AJudgment con env aterm atype) = DdB.Judgment (map (\(a,b)->(a,arrow2DT b)) con) (map arrow2DT env) (arrow2DT aterm) (arrow2DT atype)

dt2aJudgment :: DdB.Judgment -> AJudgment
dt2aJudgment (DdB.Judgment con env dtterm dttype) = AJudgment (map (\(a,b) -> (a, dt2Arrow b)) con) (map dt2Arrow env) (dt2Arrow dtterm) (dt2Arrow dttype)

typefromAJudgment :: AJudgment -> Arrowterm
typefromAJudgment ( AJudgment con env aterm atype) = atype

termfromAJudgment :: AJudgment -> Arrowterm
termfromAJudgment ( AJudgment con env aterm atype) = aterm

envfromAJudgment :: AJudgment -> Context
envfromAJudgment ( AJudgment con env aterm atype) = (con,env)

subst :: DdB.Preterm -> DdB.Preterm -> DdB.Preterm -> DdB.Preterm 
subst preterm l i =
  if preterm == i then
    l
  else
    case preterm of
      DdB.Pi a b -> DdB.Pi (subst a l i) (subst b (DdB.shiftIndices l 1 0)  (DdB.shiftIndices i 1 0))
      DdB.Not m -> DdB.Not (subst m l i)
      DdB.Lam m -> DdB.Lam (subst m (DdB.shiftIndices l 1 ((boundUpLim . dt2Arrow) preterm)) (DdB.shiftIndices i 1 ((boundUpLim .dt2Arrow) preterm)))
      DdB.App m n    -> DdB.App (subst m l i) (subst n l i)
      DdB.Sigma a b  -> DdB.Sigma (subst a l i) (subst b (DdB.shiftIndices l 1 0) (DdB.shiftIndices i 1 0))
      DdB.Pair m n   -> DdB.Pair (subst m l i) (subst n l i)
      DdB.Proj s m   -> DdB.Proj s (subst m l i)
      DdB.Eq a m n   -> DdB.Eq (subst a l i) (subst m l i) (subst n l i)
      DdB.Disj a b -> DdB.Disj (subst a l i) (subst b l i)
      DdB.Iota h t -> DdB.Iota h (subst t l i)
      DdB.Unpack a b c d -> DdB.Unpack (subst a l i) (subst b l i) (subst c l i) (subst d l i)
      DdB.Case p m termLst -> DdB.Case (subst p l i) (subst m l i) (map (\t -> subst t l i) termLst)
      others -> others

-- | Like `subst`, but `l` is shifted by `d` plus the number of binders above each occurrence of `i`, where `i` must be closed.
-- Shifting `l` down by a negative `d` beforehand would merge the variables bound inside `l` with the shifted ones.
-- The shift at each occurrence must not be negative either, or a variable bound inside `l` and a free one could get the same index.
-- Wani keeps it non-negative: only piIntro substitutes a child proof from a longer context (by n), and there `i` sits under n lambdas.
substShifted :: DdB.Preterm -> DdB.Preterm -> Int -> DdB.Preterm -> DdB.Preterm
substShifted preterm l d i =
  if preterm == i then
    DdB.shiftIndices l d 0
  else
    case preterm of
      DdB.Pi a b -> DdB.Pi (substShifted a l d i) (substShifted b l (d+1) i)
      DdB.Not m -> DdB.Not (substShifted m l d i)
      DdB.Lam m -> DdB.Lam (substShifted m l (d+1) i)
      DdB.App m n    -> DdB.App (substShifted m l d i) (substShifted n l d i)
      DdB.Sigma a b  -> DdB.Sigma (substShifted a l d i) (substShifted b l (d+1) i)
      DdB.Pair m n   -> DdB.Pair (substShifted m l d i) (substShifted n l d i)
      DdB.Proj s m   -> DdB.Proj s (substShifted m l d i)
      DdB.Eq a m n   -> DdB.Eq (substShifted a l d i) (substShifted m l d i) (substShifted n l d i)
      DdB.Disj a b -> DdB.Disj (substShifted a l d i) (substShifted b l d i)
      DdB.Iota h t -> DdB.Iota h (substShifted t l d i)
      DdB.Unpack a b c d' -> DdB.Unpack (substShifted a l d i) (substShifted b l d i) (substShifted c l d i) (substShifted d' l d i)
      DdB.Case p m termLst -> DdB.Case (substShifted p l d i) (substShifted m l d i) (map (\t -> substShifted t l d i) termLst)
      others -> others

partialSubstSet :: DdB.Preterm -> DdB.Preterm -> DdB.Preterm -> [DdB.Preterm]
partialSubstSet preterm l i =
  if preterm == i then [l,i]
  else
    case preterm of
      DdB.Pi a b -> map DdB.Pi (partialSubstSet a l i) <*> (partialSubstSet b (DdB.shiftIndices l 1 0)  (DdB.shiftIndices i 1 0))
      DdB.Sigma a b  -> map DdB.Sigma (partialSubstSet a l i) <*> (partialSubstSet b (DdB.shiftIndices l 1 0) (DdB.shiftIndices i 1 0))
      DdB.Not m -> map DdB.Not (partialSubstSet m l i)
      DdB.Lam m -> map DdB.Lam (partialSubstSet m (DdB.shiftIndices l 1 ((boundUpLim . dt2Arrow) preterm)) (DdB.shiftIndices i 1 ((boundUpLim .dt2Arrow) preterm)))
      DdB.App m n -> map DdB.App (partialSubstSet m l i) <*> (partialSubstSet n l i)
      DdB.Pair m n -> map DdB.Pair (partialSubstSet m l i) <*> (partialSubstSet n l i)
      DdB.Proj s m -> map (DdB.Proj s) (partialSubstSet m l i)
      DdB.Eq a m n -> map DdB.Eq (partialSubstSet a l i) <*> (partialSubstSet m l i) <*> (partialSubstSet n l i)
      DdB.Disj a b -> map DdB.Disj (partialSubstSet a l i) <*> (partialSubstSet b l i)
      DdB.Iota h t -> map (DdB.Iota h) (partialSubstSet t l i)
      DdB.Unpack a b c d -> map DdB.Unpack (partialSubstSet a l i) <*> (partialSubstSet b l i) <*> (partialSubstSet c l i) <*> (partialSubstSet d l i)
      DdB.Case p m termLst -> map DdB.Case (partialSubstSet p l i) <*> (partialSubstSet m l i) <*> traverse (\t -> partialSubstSet t l i) termLst
      others -> [others]

arrowSubst :: Arrowterm -- ^ origin
  -> Arrowterm -- ^ 代入内容
  -> Arrowterm -- ^ 代入先
  -> Arrowterm
arrowSubst term i m= 
  dt2Arrow $ subst (arrow2DT term) (arrow2DT i) (arrow2DT m)

arrowSubstShifted :: Arrowterm -- ^ origin
  -> Arrowterm -- ^ the term to substitute
  -> Int -- ^ how much longer the context of origin is than that of the term to substitute
  -> Arrowterm -- ^ the closed term to be replaced
  -> Arrowterm
arrowSubstShifted term i d m =
  dt2Arrow $ substShifted (arrow2DT term) (arrow2DT i) d (arrow2DT m)

partialSubstSetaTerm :: Arrowterm -- ^ origin
  -> Arrowterm -- ^ 代入内容
  -> Arrowterm -- ^ 代入先
  -> [Arrowterm]
partialSubstSetaTerm term i m=
  map dt2Arrow $ partialSubstSet (arrow2DT term) (arrow2DT i) (arrow2DT m)

type Arrowrule = QT.DTTrule

downSide' ::  UDT.Tree Arrowrule AJudgment -> AJudgment
downSide' (UDT.Tree label node daughters) = node

changeDownSide' :: UDT.Tree Arrowrule AJudgment -> AJudgment -> UDT.Tree Arrowrule AJudgment
changeDownSide' (UDT.Tree label node daughters) newnode = UDT.Tree label newnode daughters

aTreeTojTree' :: UDT.Tree Arrowrule AJudgment -> UDT.Tree QT.DTTrule DdB.Judgment
aTreeTojTree' (UDT.Tree label node daughters)= UDT.Tree label (a2dtJudgment node) (map aTreeTojTree' daughters)

jTreeToaTree' :: UDT.Tree QT.DTTrule DdB.Judgment -> UDT.Tree Arrowrule AJudgment
jTreeToaTree' (UDT.Tree label node daughters)=UDT.Tree label (dt2aJudgment node) (map jTreeToaTree' daughters)

-- | generate free constraint from given word
genFreeCon ::  Arrowterm -- ^ term
  -> String -- ^ "hoge"
  ->  Arrowterm
genFreeCon term hoge =
  if isFreeCon term ( Conclusion $ DdB.Con $ T.pack hoge)
    then
       Conclusion $ DdB.Con $ T.pack hoge
    else
      genFreeCon term $hoge++hoge

-- | whether DdB.Con "hoge" is free or not
isFreeCon ::  Arrowterm  -- ^ term
  ->  Arrowterm  -- ^ DdB.Con "hoge"
  -> Bool
isFreeCon term con=
  let term' =  arrowSubst term con con
      term'' =  arrowSubst term ( Conclusion $ DdB.Var 0) con
  in term' == term''

--形だけ比較
canBeSame :: Int ->   Arrowterm ->   Arrowterm -> Bool
canBeSame _ (  Conclusion DdB.Type) (  Conclusion DdB.Type) = True
canBeSame lim (  Conclusion (DdB.Var anum)) (  Conclusion (DdB.Var anum')) =
  anum == anum' || anum <= lim
canBeSame _ (Conclusion (DdB.Con t)) (Conclusion (DdB.Con t')) = t == t'
canBeSame lim (  Conclusion (DdB.Var anum)) a = 
  case a of 
    ArrowEq _ _ _ -> False
    _ -> True
  -- anum <= lim
canBeSame lim a (  Conclusion (DdB.Var anum))  = 
  case a of 
    ArrowEq _ _ _ -> False
    _ -> True
  -- anum <= lim
-- con lists the innermost binder first: the body is under all of them, the last under none.
canBeSame lim (  ArrowSigma' con a) (  ArrowSigma' con' a') =
  all (\(num,(s,t)) -> canBeSame (lim+num) s t) (zip [length con, length con - 1 ..] (zip (a:con) (a':con')))
canBeSame lim (  ArrowApp a1 a2) (  ArrowApp a1' a2')=
   canBeSame lim a1 a1' && canBeSame lim a2 a2'
canBeSame lim (  ArrowProj s a) (  ArrowProj s' a') =
  s == s' && canBeSame lim a a'
canBeSame lim ( ArrowProj _ _) a = 
  case a of 
    ArrowEq _ _ _ -> False
    _ -> True
  -- anum <= lim
canBeSame lim (  ArrowPair a1 a2) (  ArrowPair a1' a2')=
  canBeSame lim a1 a1' && canBeSame lim a2 a2'
canBeSame lim (  ArrowLam a) (  ArrowLam a') = canBeSame (lim+1) a a'
canBeSame lim (  Arrow con a) (  Arrow con' a') =
   all (\(num,(s,t)) -> canBeSame (lim+num) s t) (zip [length con, length con - 1 ..] (zip (a:con) (a':con')))
canBeSame lim (  ArrowEq a b t) (  ArrowEq a' b' t') =
  canBeSame lim a a' && canBeSame lim b b' && canBeSame lim t t'
canBeSame lim (ArrowDisj a b) (ArrowDisj a' b') = canBeSame lim a a' && canBeSame lim b b'
canBeSame lim (ArrowIota h t) (ArrowIota h' t') = h == h' && canBeSame lim t t'
canBeSame lim (ArrowUnpack a b c d) (ArrowUnpack a' b' c' d') = canBeSame lim a a' && canBeSame lim b b' && canBeSame lim c c' && canBeSame lim d d'
canBeSame lim (ArrowConst enumLabel num const) (ArrowConst enumLabel' num' const') = and [enumLabel==enumLabel', num==num', const==const']
canBeSame lim (ArrowEnum enumLabel constLst) (ArrowEnum enumLabel' constLst') = and [enumLabel==enumLabel',constLst==constLst']
canBeSame lim (ArrowCase p m termLst) (ArrowCase p' m' termLst') = and $ zipWith (canBeSame lim) (p:(m:termLst)) (p':(m':termLst'))
canBeSame lim other other' = False

--形だけ比較
canBeSame' :: Int ->   Arrowterm ->   Arrowterm -> [(Arrowterm,Arrowterm)]
-- canBeSame' _ (  Conclusion DdB.Top) (  Conclusion DdB.Top) = []
-- canBeSame' _ (  Conclusion DdB.Bot) (  Conclusion DdB.Bot) = []
canBeSame' _ (  Conclusion DdB.Type) (  Conclusion DdB.Type) = []
canBeSame' lim (  Conclusion (DdB.Var anum)) (  Conclusion (DdB.Var anum')) =[(aVar anum,aVar anum')]
canBeSame' _ (Conclusion (DdB.Con t)) (Conclusion (DdB.Con t')) = [(aCon t,aCon t')]
canBeSame' lim (  Conclusion (DdB.Var anum)) a = [(aVar anum,a)]
canBeSame' lim a (  Conclusion (DdB.Var anum))  = [(a,aVar anum)]
canBeSame' lim (  ArrowSigma' con a) (  ArrowSigma' con' a') =
  concatMap (\(num,(s,t)) -> canBeSame' (lim+num) s t) (zip [0..] (zip (a:con) (a':con')))
canBeSame' lim (  ArrowApp a1 a2) (  ArrowApp a1' a2')=
   canBeSame' lim a1 a1' ++ canBeSame' lim a2 a2'
canBeSame' lim (  ArrowProj s a) (  ArrowProj s' a') =
  if s == s' then canBeSame' lim a a' else [(ArrowProj s a, ArrowProj s' a')]
canBeSame' lim (  ArrowPair a1 a2) (  ArrowPair a1' a2')=
  canBeSame' lim a1 a1' ++ canBeSame' lim a2 a2'
canBeSame' lim (  ArrowLam a) (  ArrowLam a') = canBeSame' lim a a'
canBeSame' lim (  Arrow con a) (  Arrow con' a') =
   concatMap (\(num,(s,t)) -> canBeSame' (lim+num) s t) (zip [0..] (zip (a:con) (a':con')))
canBeSame' lim (  ArrowEq a b t) (  ArrowEq a' b' t') =
  canBeSame' lim a a' ++ canBeSame' lim b b' ++ canBeSame' lim t t'
canBeSame' lim (ArrowDisj a b) (ArrowDisj a' b') = canBeSame' lim a a' ++ canBeSame' lim b b'
canBeSame' lim (ArrowIota h t) (ArrowIota h' t') = if h == h' then canBeSame' lim t t' else []
canBeSame' lim (ArrowUnpack a b c d) (ArrowUnpack a' b' c' d') = canBeSame' lim a a' ++ canBeSame' lim b b' ++ canBeSame' lim c c' ++ canBeSame' lim d d'
canBeSame' lim (ArrowConst enumLabel num const) (ArrowConst enumLabel' num' const') = if and [enumLabel==enumLabel', num==num', const==const'] then [((ArrowConst enumLabel num const),(ArrowConst enumLabel' num' const'))] else []
canBeSame' lim (ArrowEnum enumLabel constLst) (ArrowEnum enumLabel' constLst') = if and [enumLabel==enumLabel',constLst==constLst'] then [((ArrowEnum enumLabel constLst),(ArrowEnum enumLabel' constLst'))] else []
canBeSame' lim (ArrowCase p m termLst) (ArrowCase p' m' termLst') = canBeSame' lim p p' ++ canBeSame' lim m m' ++ concat (zipWith (canBeSame' lim) termLst termLst')
canBeSame' lim other other' = [(other,other')]

-- | [b,a,f] for (f(a))(b)
termsInAppTerm :: Arrowterm -> [Arrowterm]
termsInAppTerm appTerm =
  case appTerm of
    ArrowApp f t -> t : (termsInAppTerm f)
    f -> [f]

addApp ::Int -> Arrowterm -> Arrowterm
-- addApp 0 base = base
-- addApp num base = addApp (num - 1) $ ArrowApp (shiftIndices base 1 ((minimum $ varsInaTerm base) -1)) (Conclusion $ DdB.Var 0)
addApp num base = foldl (\b a -> ArrowApp b (Conclusion $ DdB.Var a)) base $reverse [0..(num-1)]

addLam :: Int -> Arrowterm -> Arrowterm
addLam num term =
  if num > 0 then ArrowLam $ addLam (num - 1) (shiftIndices term 1 ((minimum $ varsInaTerm term) -1)) else term

addLam' :: Int -> Arrowterm -> Arrowterm
addLam' 0 term = term
addLam' num term = ArrowLam $ addLam' (num - 1) term

rmLam :: Int -> M.Maybe Arrowterm -> M.Maybe Arrowterm
rmLam 0 term = term
rmLam num term =
  case term of
    M.Just (ArrowLam a) -> maybe M.Nothing M.Just (rmLam (num-1) $ M.Just a)
    _ -> M.Nothing

sameCon :: Context -> Context -> Bool
sameCon (sigCon1,varCon1) (sigCon2,varCon2) = 
  let varCon = zip (reverse varCon1) (reverse varCon2)
      sigCon = zip (reverse sigCon1) (reverse sigCon2)
  in 
    foldl (\b (sig1,sig2) -> b && sig1 == sig2) (foldl (\b (var1,var2) -> b && arrowNotat var1 == arrowNotat var2) True varCon) sigCon

sameTerm :: (Context,Arrowterm) -> (Context,Arrowterm) -> Bool
sameTerm (con1,term1) (con2,term2) =
  let len1 = contextLen con1
      len2 =  contextLen con2
    in 
      (sameCon con1 con2) &&
        if len1 > len2 
          then  arrowNotat term1 == shiftIndices (arrowNotat term2) (len1- len2) 0 
          else   arrowNotat term2 == shiftIndices (arrowNotat term1) (len2- len1) 0

subTermTypes :: (Context,[Arrowterm]) -> Arrowterm -> [(M.Maybe Arrowterm,([Arrowterm],Arrowterm))]
subTermTypes ((sig,var),ex) aTerm = 
  let self = ((searchType (sig,ex++var) aTerm),(ex,aTerm))
  in 
    case aTerm of
      Conclusion _ -> [self]
      ArrowSigma' ars ar -> self : (concatMap (\(bs,a) -> subTermTypes ((sig,var),bs++ex) a) (zip (tail $ L.tails (ar:ars)) $ ar:ars))
      ArrowApp ar ar' -> L.nub $ self : ((case searchType (sig,ex++var) ar of M.Just (Arrow lst _) -> [((M.Just (head $reverse lst)),(ex,ar'))]; _ -> [] ) ++ concatMap (subTermTypes ((sig,var),ex)) [ar,ar'])
      ArrowPair ar ar' -> self : concatMap (subTermTypes ((sig,var),ex)) [ar,ar'] 
      ArrowProj as ar -> self : (subTermTypes ((sig,var),ex)) ar
      ArrowLam ar -> (subTermTypes (((L.nub $("lambdaDummy",aType):sig),var),(aCon "lambdaDummy"):ex)) ar
      Arrow ars ar -> self : (concatMap (\(bs,a) -> subTermTypes ((sig,var),bs++ex) a) (zip (tail $ L.tails (ar:ars)) $ ar:ars))
      ArrowEq ar ar' ar2 -> self : concatMap (subTermTypes ((sig,var),ex)) [ar,ar',ar2]  
      ArrowDisj a b -> self : concatMap (subTermTypes ((sig,var),ex)) [a,b]
      ArrowIota h t -> self : (subTermTypes ((sig,var),ex)) t
      ArrowUnpack a b c d -> self : concatMap (subTermTypes ((sig,var),ex)) [a,b,c,d]  -- ^ Unpack P L M N
      _ -> []

searchType :: Context -> Arrowterm -> M.Maybe Arrowterm
searchType (sigCon,varCon) term =
  case term of
    Conclusion (DdB.Type) -> M.Just (Conclusion DdB.Kind)
    Conclusion (DdB.Var num) -> if (num >= length varCon) then D.trace (show $ AJudgment sigCon varCon term (aCon "notFound1")) M.Nothing else M.Just $ shiftIndices (varCon !! num) (num+1) 0
    Conclusion (DdB.Con txt) -> lookup txt sigCon
    Conclusion (DdB.Kind) -> Nothing
    Conclusion (DdB.Bot) -> M.Just (Conclusion DdB.Type)
    Conclusion (DdB.Top) -> M.Just (Conclusion DdB.Type)
    ArrowSigma' ars ar -> case searchType (sigCon,(ars ++ varCon)) ar  of--雑
        Just t->
          case arrowNotat t of 
            Conclusion DdB.Type ->  M.Just (Conclusion DdB.Type)
            Conclusion DdB.Kind -> M.Just (Conclusion DdB.Kind)
            t -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound2"))--} M.Nothing
        _ -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound3"))--} M.Nothing
    Arrow ars ar -> 
      case searchType (sigCon,(ars ++ varCon)) ar of --雑
        Just t->
          case arrowNotat t of 
            Conclusion DdB.Type ->  M.Just (Conclusion DdB.Type)
            Conclusion DdB.Kind -> M.Just (Conclusion DdB.Kind)
            t -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound4"))--} M.Nothing
        _ -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound5"))--} M.Nothing
    ArrowApp ar ar' ->
      let fType = searchType (sigCon,varCon) ar
          xType = searchType (sigCon,varCon) ar'
      in case (fType,xType) of (M.Just (Arrow (h:t) res),Just x) -> M.Just $ shiftIndices (arrowSubst (Arrow (init (h:t)) res) x (aVar 0)) (-1) 0; _ ->{-- D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound"))--} M.Nothing --雑
    ArrowPair ar ar' -> 
      let arType = searchType (sigCon,varCon) ar
          arType' = searchType (sigCon,varCon) ar' 
      in case (arType,arType') of
        (M.Just t,M.Just t') -> M.Just (arrowNotat $ArrowSigma' [t] (t'))
        _ -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound6"))--} Nothing
    ArrowProj as ar ->  case betaReduce ar of
      ArrowPair x y -> searchType (sigCon,varCon) (case as of ArrowFst -> x ; ArrowSnd -> y)
      u -> 
        case (searchType (sigCon,varCon) u) of
          Just (ArrowSigma' h t) ->
            case as of 
              ArrowFst -> M.Just (last h) 
              ArrowSnd -> M.Just $ arrowNotat $ shiftIndices (arrowSubst (ArrowSigma' (init h) t) (ArrowProj ArrowFst u) (aVar 0)) (-1) 1
          _ -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound7"))--} M.Nothing
    ArrowLam ar -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound8"))--} M.Nothing -- 引数部分の型がないから
    ArrowEq ar ar' ar2 ->  M.Just aType -- 雑
    ArrowEnum _ _ -> M.Just aType
    _ -> {--D.trace (show $ A.AJudgement (sigCon,varCon) term (A.aCon "notFound9"))--} M.Nothing