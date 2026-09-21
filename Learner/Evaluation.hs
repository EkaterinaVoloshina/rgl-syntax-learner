module Learner.Evaluation(eval, evalToUD, evalTerm, compareTrees, compareTree, equalTrees,
interpretFun, constructTable, filterFields, lookupUDTag, lookupRecord, lookupValues, getParamValues, findType,
contrast) where

import qualified Data.Map as Map
import GF.Text.Pretty hiding (empty)
import GF.Grammar.Grammar hiding (Rule(..))
import Data.Char (toUpper,toLower)
import Data.Maybe
import GF.Infra.Ident
import GF.Grammar.Lookup
import Control.Monad
import Data.List
import qualified Data.List
import GF.Data.Operations
import GF.Infra.Option
import GF.Grammar.Printer
import Data.Map.Strict (fromListWith, toList)
import Data.List (sort)
import Data.Function(on)
import Learner.Config
import Learner.CodeGen
import Data.Char (toUpper, isLower)
import Debug.Trace(trace)


type UDTag = [(String, String)]
type GFTag = String

data TypeTable = Tab GFTag UDTag [TypeTable] | Node GFTag UDTag | EmptyNode
    deriving (Show, Eq)


data FunTable = FT GFTag [FunTable] | FN GFTag
    deriving (Show)

data AnnotatedTypeTable = ATab GFTag UDTag [AnnotatedTypeTable] | ANode GFTag UDTag Bool [GFTag] | AEmptyNode
    deriving (Show, Eq)

data ParamTable = ParamT String [ParamTable] | ParamN String deriving (Show, Eq)

allUDKeys (Tab _ ud ts) = map fst ud ++ concatMap allUDKeys ts
allUDKeys (Node _ ud)   = map fst ud
allUDKeys EmptyNode     = []

exceptions = [P (P (Vr (identS "vp")) (LIdent (rawIdentS "c2"))) (LIdent (rawIdentS "s"))]

eval gr cfg trees patts oType Nothing = (-1, [], [], [], 0)
eval gr cfg trees patts oType (Just fun) = (fromIntegral (length (filter (`elem` res') res)) / fromIntegral (length res), filter (`notElem` res') res, res', result, length res)
    where
        (CncFun _ f _ _) = snd $ head (snd fun)
        (L _ abs) = fromJust f
        (R rs) = unpack abs
        headType = showIdent (idx (head patts))
        getMapTypes (RecType ts) = Map.fromList (map (\(LIdent l, _, t) -> (showRawIdent l, concatMap (\x -> constructTable x gr cfg (toTitle (cfgIso3 cfg))) (constParam (findType cfg l t)))) ts)

        args' =  Map.fromList (map (\p -> (showIdent (idx p), getMapTypes (var_type p))) patts)

        result = concatMap (\x -> map (\y -> (fst x, y)) (snd x)) (concatMap (evalTerm gr cfg oType args') rs)
        patts' =  map (getUpdatedPatterns patts headType) result

        res = query cfg trees patts
        res' = nub $ concatMap (query cfg trees) patts'

        unpack (Abs _ _ abs) = unpack abs
        unpack abs = abs

        toTitle (c:cs) = toUpper c:cs

constParam xxs = go (filter (not . null) xxs)
    where
        go [] = []
        go xs | (nub $ map length xs) == [1] = nub $ map (\[x] -> ParamN x) xs
        go xs = map (uncurry getParamT) (Map.toList $ Map.fromListWith (++) (map (\(x':xs') -> (x', [xs'])) xs))

        getParamT x [[]] = ParamN x
        getParamT x y  =  ParamT x (constParam y)



-- TODO: non binary
getUpdatedPatterns patts head  ((b1, b2), (p1, p2)) = if head == b1 then [update b1 (Just b2) (toFeat p1) (findPattern b1 patts), update b2 Nothing (toFeat p2) (findPattern b2 patts)] else [update b2 Nothing (toFeat p2) (findPattern b2 patts), update b1 (Just b2) (toFeat p1) (findPattern b1 patts)]
    where
            update b (Just b2) p1 p2 | isJust (morpho p2) = p2 {morpho = Just (nubFeats (fromJust (morpho p2) ++  p1)), lin_order = Before b2}
            update b (Just b2) p1 p2 | isNothing (morpho p2) = p2 {morpho = Just p1, lin_order = Before b2}
            update b Nothing p1 p2 | isJust (morpho p2)= p2 {morpho =Just (nubFeats (fromJust (morpho p2) ++  p1))}
            update b Nothing p1 p2 | isNothing (morpho p2) = p2 {morpho = Just p1}

            -- Val (Match/Not) has no Eq instance, so dedupe structurally via show.
            nubFeats = nubBy (\(f,v) (f',v') -> f==f' && show v==show v')

            findPattern b []  = QueryPattern { pos = Nothing
                                             , rel = Nothing
                                             , morpho = Nothing
                                             , idx = identW
                                             , var_type = Meta 0
                                             , lin_order = NA
                                             }
            findPattern b (patt:patts) | idx patt == identS b = patt
            findPattern b (patt:patts)                        = findPattern b patts

            toFeat x = map (\(k, y) -> (k, Match y)) (groupTuples (filter (/=("", "")) x))
            groupTuples tuples = [(k, sort v) | (k, v) <- grouped tuples]
            grouped tuples = toList $ fromListWith (++) [(k, [v]) | (k, v) <- tuples]

            mapFst f (a, b) = (f a, b)


compareTrees [] = []
compareTrees (x:xs) = (x':compareTrees ys')
    where (x', ys') = compareTree x xs []

compareTree t [] res = (t, res)
compareTree t (y:ys) res | eq = compareTree t' ys res
    where (eq, t') = equalTrees t y
compareTree t (y:ys) res      = compareTree t ys (y:res)

equalTrees :: AnnotatedTypeTable -> AnnotatedTypeTable -> (Bool, AnnotatedTypeTable)
equalTrees (ATab gf ud ts) (ATab gf' _ ts') | gf == gf' = (and eqs, ATab gf ud ts'')
    where (eqs, ts'') = unzip $ map (\(x, y) -> equalTrees x y) (zip ts ts')
equalTrees (ANode gf ud True cond@(x:xs)) (ANode gf' _ False []) | gf == gf' = (True, ANode gf ud True cond)
equalTrees (ANode gf ud False []) (ANode gf' _ True cond@(x:xs)) | gf == gf' = (True, ANode gf ud True cond)
equalTrees (ANode gf ud b1 cond) (ANode gf' _ b2 cond') | gf == gf' = (True, ANode gf ud (b1 && b2) (nub $ cond ++ cond'))
equalTrees t t' = (False, t)


evalToUD cfg (ATab gf ud t) = map mapT (concatMap (evalToUD cfg) t)
    where mapT ([], cond) = ([], cond)
          mapT  (x, cond)  = (ud ++ x, cond)
evalToUD cfg (ANode gf ud True cond) = [(ud, concatMap (filter (/= ("", "")) . lookupUDTag cfg) cond)]
evalToUD cfg (ANode gf ud False cond) = []
evalToUD cfg AEmptyNode = []

evalTerm gr cfg t args (LIdent ident, (_, f)) = map getPatts res
    where
        toTitle (c:cs) = toUpper c:cs
        getMapTypes (RecType ts) =  Map.fromList (map (\(LIdent l, _, t) -> (showRawIdent l, concatMap (\x -> constructTable x gr cfg (toTitle (cfgIso3 cfg)))  (constParam $ findType cfg l t))) ts)
        t' = concatMap filterFields $ fromJust (Map.lookup (showRawIdent ident) (getMapTypes t))
        res = interpretFun cfg args t' [] f

        fieldTag = filter (/= ("", "")) (lookupRecord cfg (showRawIdent ident))

        patt' _ _ [] [] = [([], [])]
        patt' canExpress1 canExpress2 xs ys = concat [contrast canExpress1 canExpress2 x y | x <- xs, y <- ys]
        canExpress base key = maybe False (any (elem key . allUDKeys) . concat . Map.elems)
                                           (Map.lookup base args)
 
        getPatts ((base1, arg1), (base2, arg2)) = ((base1, base2), [(tagIf base1 tags1, tagIf base2 tags2) | (tags1, tags2) <- patt' (canExpress base1) (canExpress base2) (getUD arg1) (getUD arg2)])
            where tagIf base tags | base == "vp" = nub (fieldTag ++ tags)
                                   | otherwise    = tags
        getUD xs = [ (concatMap snd path ++ ownUd, sharedUd)
                   | (path, cond) <- xs
                   , let (ownLits, sharedLits) = partition (Data.List.isPrefixOf "own:") cond
                   , let ownUd    = concatMap (filter (/= ("", "")) . lookupUDTag cfg . drop 4) ownLits
                   , let sharedUd = concatMap (filter (/= ("", "")) . lookupUDTag cfg) sharedLits
                   , consistentTags (concatMap snd path ++ ownUd)
                   ]
        consistentTags tags = and [v == v' | (k, v) <- tags, (k', v') <- tags, k == k']


contrast canExpress1 canExpress2 (tags1, cond1) (tags2, cond2)
    | and ok1 && and ok2 = [(tags1 ++ concat self1 ++ concat cross2, tags2 ++ concat self2 ++ concat cross1)]
    where
        (ok1, self1, cross1) = unzip3 (map (\x -> checkTag canExpress2 x tags2) cond1)
        (ok2, self2, cross2) = unzip3 (map (\x -> checkTag canExpress1 x tags1) cond2)

        checkTag canExpressOther (param, val) tags =
            case lookup param tags of
              Just val'                       -> (val == val', [], [])
              Nothing | canExpressOther param -> (True, [], [(param, val)])
                      | otherwise              -> (True, [(param, val)], [])
contrast _ _ (tags1, cond1) (tags2, cond2) = []

interpretFun cfg args t vars (S t1 _) = interpretFun cfg args t vars t1
interpretFun cfg args t vars (T TRaw ts) = concatMap getF ts
    where
        getF (PV y, x) = interpretFun cfg args (concatMap stepF t) (addedVars (showIdent y)) x
        getF (_, x) = interpretFun cfg args t vars x
        addedVars y = (y, map getValues t):vars
        stepF (Tab _ _ ts') = ts'
        stepF _ = []

interpretFun cfg args t vars c@(C x1 x2) = getBases (stripExceptions c)
     where
        valMap = Map.fromList vars
        f xs = compareTrees (map (\(_,x,_) -> x) xs)

        stripExceptions (C c1 c2) | c1 `elem` exceptions = c2
        stripExceptions (C c1 c2) | c2 `elem` exceptions =  c1
        stripExceptions (C c1 c2) = C (stripExceptions c1) (stripExceptions c2)
        stripExceptions e = e

        getBases (C c1 c2) = [(annotate c1, annotate c2)]
        getBases _ = []

        annotate x = let base = findBase x in (base, snd (fun2Table cfg args valMap base [] 0 x))

        findBase (P (Vr id) (LIdent id2)) = showIdent id
        findBase (P p (LIdent id2)) = findBase p
        findBase (S s1 s2) = findBase s1
        findBase x = trace ("BASE: " ++ show x) ""

interpretFun cfg args t vars (R x) =  concatMap (\(_, (_, r)) -> interpretFun cfg args t vars r) x
interpretFun cfg args t vars x = []


evalSelector :: Map.Map String (Map.Map String [TypeTable]) -> Map.Map String [GFTag] -> String -> Term -> [(GFTag, [GFTag])]
evalSelector args vars self (S (T TRaw rows) sel) =  concatMap row rows
    where
        selValues = evalSelector args vars self sel
        literalVals = nub [showIdent p | (PP (_, p) _, _) <- rows]
        own = case sel of
                P (Vr v) (LIdent _) | showIdent v == self -> ("own:" ++)
                _                                          -> id
        row (PP (_, p) subs, rest) = [(v, nub (map own (pattNames p subs) ++ c)) | (v, c) <- evalSelector args vars self rest ]
        row (PV p, rest)        = concatMap (\(sv, _) -> evalSelector args (Map.insert (showIdent p) [sv] vars) self rest)
                                        (filter (\(sv, _) -> sv `notElem` literalVals) selValues)
        row (_, rest)             = evalSelector args vars self rest

        pattNames p subs = showIdent p : concatMap subNames subs
        subNames (PP (_, p) subs) = pattNames p subs
        subNames _                 = []
evalSelector args vars self (QC (_, v)) = [(showIdent v, [])]
evalSelector args vars self (Vr id) = [(v, []) | v <- nub (fromMaybe [] (Map.lookup (showIdent id) vars))]
evalSelector args vars self (P (Vr id) (LIdent id2)) = [(v, []) | v <- nub (map getValues (fromJust (Map.lookup (showRawIdent id2) (fromJust (Map.lookup (showIdent id) args)))))]
evalSelector args vars self (App (QC (_, v1)) arg) = [(showIdent v1 ++ " " ++ av, ac) | (av, ac) <- evalSelector args vars self arg]
evalSelector _ _ _ _ = []



fun2Table :: Config -> Map.Map String (Map.Map String [TypeTable]) -> Map.Map String [GFTag] -> String -> [([(GFTag, UDTag)], [GFTag])] -> Int -> Term -> (Int, [([(GFTag, UDTag)], [GFTag])])
fun2Table cfg args vars self res idx s@(S (T TRaw _) _) = (idx+1, newRes)
    where
        leaves = evalSelector args vars self s
        newRes = nub [(els, nub (cond ++ extraCond)) | (els, cond) <- res, Just (tag, _) <- [atPos els idx], (v, extraCond) <- leaves, tag == v]
fun2Table cfg args vars self res idx (S s1 s2) = fun2Table cfg args vars self res' idx' s2
    where (idx', res') = fun2Table cfg args vars self res idx s1
fun2Table cfg args vars self []  idx t@(P p (LIdent id2))
    | Just (tags, ts) <- resolveField cfg args t
    = (idx, map (\r -> (mergeTags tags r, [])) (concatMap flatten ts))
    where
        mergeTags tags ((gf, ud):rest) = (gf, tags ++ ud) : rest
        mergeTags tags []               = []
fun2Table cfg args vars self res idx (P (Vr id) (LIdent id2)) = (idx+1, newRes)
    where
        values = map fst (concat $ concatMap flatten (fromJust (Map.lookup (showRawIdent id2) (fromJust (Map.lookup (showIdent id) args)))))
        newRes = [(els, nub (cond ++ ["own:" ++ tag])) | (els, cond) <- res, Just (tag, _) <- [atPos els idx], tag `elem` values]
fun2Table cfg args vars self res idx (P p (LIdent id2)) = (idx', res')
    where (idx', res') = fun2Table cfg args vars self res idx p
fun2Table cfg args vars self res idx (Vr id) = (idx+1, res)
fun2Table cfg args vars self res idx (QC (_, v)) = (idx+1, filter (\x -> maybe False ((== showIdent v) . fst) (atPos (fst x) idx)) res)
fun2Table cfg args vars self _  idx _ = (idx,[])

-- helper functions
flatten (Tab gf ud t) | isLower (head gf) = map (mergeTag (filter (/= ("", "")) ud)) (concatMap flatten t)
                       | otherwise         = concatMap (map ((gf, ud):) . flatten) t
    where
        mergeTag extra ((gf', ud'):rest) = (gf', extra ++ ud') : rest
        mergeTag extra []                = []
flatten (Node gf ud) = [[(gf, ud)]]
flatten _ = [[]]

atPos xs i | i >= 0 && i < length xs = Just (xs !! i)
atPos xs i                = Nothing


resolveField :: Config -> Map.Map String (Map.Map String [TypeTable]) -> Term -> Maybe (UDTag, [TypeTable])
resolveField cfg args (P (Vr id) (LIdent id2)) =
    (,) [] <$> (Map.lookup (showRawIdent id2) =<< Map.lookup (showIdent id) args)
resolveField cfg args (P p (LIdent id2)) = do
    (tagsSoFar, ts) <- resolveField cfg args p
    let narrowed = filter (\t -> ttLabel t == showRawIdent id2) ts
        ownTag   = concatMap (filter (/= ("", "")) . ttTag) narrowed
    return (tagsSoFar ++ ownTag, concatMap ttChildren narrowed)
resolveField cfg args _ = Nothing

ttLabel (Tab gf _ _) = gf
ttLabel (Node gf _)  = gf
ttLabel EmptyNode     = ""

ttTag (Tab _ ud _) = ud
ttTag (Node _ ud)  = ud
ttTag EmptyNode     = []

ttChildren (Tab _ _ cs) = cs
ttChildren n@(Node _ _) = [n]
ttChildren EmptyNode     = [EmptyNode]

findType cfg l (Sort id) | showIdent id == "Str" = [[showRawIdent l]]
findType cfg l x = findType' cfg x
findType' cfg (Sort id) | showIdent id /= "Str" = [[showIdent id]]
findType' cfg (QC (_, id)) = [[showIdent id]]
findType' cfg (Table (QC (_, id)) t) = map (showIdent id:) (findType' cfg t)
findType' cfg (RecType ts)  = concatMap (\(LIdent id,_,t) -> findTypeField id t) ts
    where
        findTypeField id (Sort tid) | showIdent tid == "Str" = [[showRawIdent id]]
        findTypeField id t                                    = map (showRawIdent id:) (findType' cfg t)
findType' cfg _ = [[]]


annotate False cond (Tab gf _ _) t@(ATab gf' ud ts) | gf == gf' = ATab gf ud (map changeToFalse ts)
    where
        changeToFalse t@(ATab gf ud ts) = ATab gf ud (map changeToFalse ts)
        changeToFalse t@(ANode gf ud _ cond') = ANode gf ud False cond'
annotate True cond (Tab gf _ _) t@(ATab gf' ud ts) | gf == gf' = ATab gf ud (map (addCond cond) ts)
    where
        addCond cond (ATab gf ud ts) = ATab gf ud (nub $ map (addCond cond) ts)
        addCond cond (ANode gf ud t cond') = ANode gf ud t (nub $ cond ++ cond')
annotate b cond cur t@(ATab gf ud ts) = ATab gf ud (map (annotate b cond cur) ts)
annotate False cond (Node gf ud) t@(ANode gf' _ _ cond') | gf == gf' = ANode gf' ud False cond'
annotate True cond (Node gf ud) t@(ANode gf' _ _ cond') | gf == gf' = ANode gf' ud True (nub (cond' ++ cond))
annotate _ cond cur t = t

constructTable :: ParamTable -> Grammar -> Config -> [Char] -> [TypeTable]
constructTable (ParamN x) gr cfg lang = case lookupValues x gr lang of
    [] -> [Node x (lookupRecord cfg x)]
    t -> map mapValuesToNode t
    where mapValuesToNode [y] = Node y (lookupUDTag cfg y)
          mapValuesToNode (y:y2:ys) = Node (y ++ " " ++ y2) (lookupUDTag cfg y ++ lookupUDTag cfg y2)
constructTable (ParamT x xs) gr cfg lang =
    case lookupValues x gr lang of
        [] -> [Tab x (lookupRecord cfg x) (concatMap (\x -> constructTable x gr cfg lang) xs)]
        t -> map mapValuesToTab t
    where mapValuesToTab [y] = Tab y (lookupUDTag cfg y) (concatMap (\x -> constructTable x gr cfg lang) xs)
          mapValuesToTab (y:y2:ys) = Tab (y ++ " " ++ y2) (lookupUDTag cfg y ++ lookupUDTag cfg y2) (concatMap (\x -> constructTable x gr cfg lang) xs)
            -- Tab y (lookupUDTag y) [Tab y2 (lookupUDTag y2) (constructTable xs gr lang)] 


lookupUDTag :: Config -> GFTag -> UDTag
lookupUDTag cfg l = getTag [ud_tag t | t <- cfgMapping cfg, ident t == (identS l)]
    where getTag [] = [("", "")]
          getTag (x:xs) = x

lookupRecord :: Config -> GFTag -> UDTag
lookupRecord cfg l = getTag [ud_tag t | t <-  cfgMapping cfg, label t == ident2label (identS l)]
    where getTag [] = [("", "")]
          getTag (x:xs) = x

lookupValues param gr lang = do
    x <- case allParamValues gr (QC (MN  (identS ("Res" ++ lang)), identS param)) of
        Ok m -> return m
        Bad  msg -> return []

    map getParamValues x

getParamValues (QC (_, idx)) = [showIdent idx]
getParamValues (App a1 a2) = getParamValues a1 ++ getParamValues a2

getValues (Node tag _) = tag
getValues (Tab tag _ _) = tag
getValues x = ""


filterFields (Tab x _ ts) | isLower (head x) = concatMap filterFields ts
filterFields (Node x _) | isLower (head x) = []
filterFields x = [x]