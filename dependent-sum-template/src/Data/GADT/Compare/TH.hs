{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE PolyKinds #-}
module Data.GADT.Compare.TH
    ( DeriveGEQ(..)
    , DeriveGCompare(..)
    , deriveGEqSuperclasses
    , deriveGCompareSuperclasses
    , GComparing, runGComparing, geq', compare'
    ) where

import Control.Applicative
import Control.Monad
import Data.Dependent.Sum
import Data.Dependent.Sum.TH.Internal
import Data.Functor.Identity
import Data.GADT.Compare
import Data.Traversable (for)
import Data.Type.Equality ((:~:) (..))
import Language.Haskell.TH
import Language.Haskell.TH.Extras
import Language.Haskell.TH.Datatype.TyVarBndr

-- A type class purely for overloading purposes
class DeriveGEQ t where
    deriveGEq :: t -> Q [Dec]

instance DeriveGEQ Name where
    deriveGEq typeName = do
        typeInfo <- reify typeName
        case typeInfo of
            TyConI dec -> deriveGEq dec
            _ -> fail "deriveGEq: the name of a type constructor is required"

instance DeriveGEQ Dec where
    deriveGEq dec = do
        eqPName <- superclassNamed ''GEq "EqP"
        eqpName <- classMethodNamed eqPName "eqp"
        eqDecs <- deriveEqForDec eqpName dec
        liftA2 (++)
            (return eqDecs)
            (liftA2 (++)
            (deriveEqPForDec eqPName eqpName dec)
            (deriveForDec ''GEq (\t -> [t| GEq $t |]) geqFunction dec))

instance DeriveGEQ t => DeriveGEQ [t] where
    deriveGEq [it] = deriveGEq it
    deriveGEq _ = fail "deriveGEq: [] instance only applies to single-element lists"

instance DeriveGEQ t => DeriveGEQ (Q t) where
    deriveGEq = (>>= deriveGEq)

deriveGEqSuperclasses :: Name -> Q [Dec]
deriveGEqSuperclasses typeName = do
    eqPName <- superclassNamed ''GEq "EqP"
    eqpName <- classMethodNamed eqPName "eqp"
    TyConI (DataD dataCxt name bndrs _ _ _) <- reify typeName
    eqType <- applyType name bndrs
    eqExists <- isInstance' ''Eq [eqType]
    let eqDec = instanceD (cxt (map return dataCxt)) (appT (conT ''Eq) (return eqType))
            [geqBoolFunction '(==)]
    eqPDec <- instanceD (cxt (map return dataCxt)) (appT (conT eqPName) (conT name))
        [geqBoolFunction eqpName]
    if eqExists then return [eqPDec] else (: [eqPDec]) <$> eqDec

geqBoolFunction funName = funD funName
    [clause [varP x, varP y]
        (normalB [| case geq $(varE x) $(varE y) of
            Just Refl -> True
            Nothing -> False
        |]) []]
  where
    x = mkName "x"
    y = mkName "y"

superclassNamed className superclassBase = do
    ClassI (ClassD superCxt _ _ _ _) _ <- reify className
    case [ name | predType <- superCxt
                , let (name, _) = classHeadToParams predType
                , nameBase name == superclassBase
         ] of
        [name] -> return name
        _ -> fail $ "deriveGEq: could not find superclass " ++ superclassBase ++ " of " ++ show className

classMethodNamed className methodBase = do
    ClassI (ClassD _ _ _ _ decs) _ <- reify className
    case [ name | SigD name _ <- decs, nameBase name == methodBase ] of
        [name] -> return name
        _ -> fail $ "deriveGEq: could not find method " ++ methodBase ++ " of " ++ show className

deriveEqForDec eqpName (InstanceD _ cxt classHead _) = do
    let (_, firstParam : _) = classHeadToParams classHead
        (dataTypeName, fixedArgs) = classHeadToParams firstParam
    dataTypeInfo <- reify dataTypeName
    case dataTypeInfo of
        TyConI (DataD dataCxt name bndrs _ cons _) -> deriveEqInstanceForType eqpName (cxt ++ dataCxt) (instanceType name fixedArgs bndrs) bndrs cons
        _ -> return []
deriveEqForDec eqpName (DataD dataCxt name bndrs _ cons _) = deriveEqInstance eqpName dataCxt name bndrs cons
deriveEqForDec _ _ = return []

deriveEqPForDec eqPName eqpName (InstanceD _ instCxt classHead _) = do
    let (_, firstParam : _) = classHeadToParams classHead
        dataTypeName = headOfType firstParam
    dataTypeInfo <- reify dataTypeName
    case dataTypeInfo of
        TyConI (DataD dataCxt _ bndrs _ cons _) -> (:[]) <$> instanceD (cxt (map return (instCxt ++ dataCxt))) (appT (conT eqPName) (return firstParam))
            [eqpFunction eqpName (changeTVFlags specifiedSpec bndrs) cons]
        _ -> return []
deriveEqPForDec eqPName eqpName (DataD dataCxt name bndrs _ cons _) = (:[]) <$> instanceD (cxt (map return dataCxt)) (appT (conT eqPName) (conT name))
    [eqpFunction eqpName (changeTVFlags specifiedSpec bndrs) cons]
deriveEqPForDec _ _ _ = return []

deriveEqInstance eqpName dataCxt name bndrs cons = do
    eqType <- applyType name bndrs
    deriveEqInstanceForType eqpName dataCxt (return eqType) bndrs cons

deriveEqInstanceForType eqpName dataCxt eqTypeQ bndrs cons = do
    eqType <- eqTypeQ
    exists <- isInstance' ''Eq [eqType]
    if exists
        then return []
        else (:[]) <$> instanceD (cxt (map return dataCxt)) (appT (conT ''Eq) (return eqType))
            [eqFunction '(==) eqpName (changeTVFlags specifiedSpec bndrs) cons]

instanceType name fixedArgs bndrs = foldl appT (conT name) (map return fixedArgs ++ map (varT . nameOfBinder) (drop (length fixedArgs) bndrs))

applyType name bndrs = foldl appT (conT name) (map (varT . nameOfBinder) bndrs)

isInstance' className types = recover (return False) (isInstance className types)

eqFunction eqName eqpName bndrs cons = funD eqName
    (  map (eqpClause eqpName bndrs) cons
    ++  [ clause [wildP, wildP] (normalB [| False |]) []
        | length cons /= 1
        ]
    )

eqpFunction eqpName bndrs cons = funD eqpName
    (  map (eqpClause eqpName bndrs) cons
    ++  [ clause [wildP, wildP] (normalB [| False |]) []
        | length cons /= 1
        ]
    )

eqpClause eqpName bndrs con = do
    let argTypes = argTypesOfCon con
        needsEqP argType = any ((`occursInType` argType) . nameOfBinder) (bndrs ++ varsBoundInCon con)

        nArgs = length argTypes
    lArgNames <- replicateM nArgs (newName "x")
    rArgNames <- replicateM nArgs (newName "y")

    clause [ conP conName (map varP lArgNames)
           , conP conName (map varP rArgNames)
           ]
        ( normalB $ foldr (\(lArg, rArg, argType) rest ->
            [| $(if needsEqP argType
                    then [| $(varE eqpName) $(varE lArg) $(varE rArg) |]
                    else [| $(varE lArg) == $(varE rArg) |])
                && $rest |])
            [| True |]
            (zip3 lArgNames rArgNames argTypes)
        ) []
    where conName = nameOfCon con

geqFunction bndrs cons = funD 'geq
    (  map (geqClause bndrs) cons
    ++  [ clause [wildP, wildP] (normalB [| Nothing |]) []
        | length cons /= 1
        ]
    )

geqClause bndrs con = do
    let argTypes = argTypesOfCon con
        needsGEq argType = any ((`occursInType` argType) . nameOfBinder) (bndrs ++ varsBoundInCon con)

        nArgs = length argTypes
    lArgNames <- replicateM nArgs (newName "x")
    rArgNames <- replicateM nArgs (newName "y")

    clause [ conP conName (map varP lArgNames)
           , conP conName (map varP rArgNames)
           ]
        ( normalB $ doE
            (  [ if needsGEq argType
                    then bindS (conP 'Refl []) [| geq $(varE lArg) $(varE rArg) |]
                    else noBindS [| guard ($(varE lArg) == $(varE rArg)) |]
               | (lArg, rArg, argType) <- zip3 lArgNames rArgNames argTypes
               ]
            ++ [ noBindS [| return Refl |] ]
            )
        ) []
    where conName = nameOfCon con

-- A monad allowing gcompare to be defined in the same style as geq
newtype GComparing a b t = GComparing (Either (GOrdering a b) t)

instance Functor (GComparing a b) where fmap f (GComparing x) = GComparing (either Left (Right . f) x)
instance Monad (GComparing a b) where
    return = pure
    GComparing (Left  x) >>= f = GComparing (Left x)
    GComparing (Right x) >>= f = f x
instance Applicative (GComparing a b) where
    pure = GComparing . Right
    (<*>) = ap

geq' :: GCompare t => t a -> t b -> GComparing x y (a :~: b)
geq' x y = GComparing (case gcompare x y of
    GLT -> Left GLT
    GEQ -> Right Refl
    GGT -> Left GGT)

compare' x y = GComparing $ case compare x y of
    LT -> Left GLT
    EQ -> Right ()
    GT -> Left GGT

runGComparing (GComparing x) = either id id x

class DeriveGCompare t where
    deriveGCompare :: t -> Q [Dec]

instance DeriveGCompare Name where
    deriveGCompare typeName = do
        typeInfo <- reify typeName
        case typeInfo of
            TyConI dec -> deriveGCompare dec
            _ -> fail "deriveGCompare: the name of a type constructor is required"

instance DeriveGCompare Dec where
    deriveGCompare dec = do
        ordPName <- superclassNamed ''GCompare "OrdP"
        comparepName <- classMethodNamed ordPName "comparep"
        ordDecs <- deriveOrdForDec comparepName dec
        liftA2 (++)
            (return ordDecs)
            (liftA2 (++)
                (deriveOrdPForDec ordPName comparepName dec)
                (deriveForDec ''GCompare (\t -> [t| GCompare $t |]) gcompareFunction dec))

instance DeriveGCompare t => DeriveGCompare [t] where
    deriveGCompare [it] = deriveGCompare it
    deriveGCompare _ = fail "deriveGCompare: [] instance only applies to single-element lists"

instance DeriveGCompare t => DeriveGCompare (Q t) where
    deriveGCompare = (>>= deriveGCompare)

deriveGCompareSuperclasses :: Name -> Q [Dec]
deriveGCompareSuperclasses typeName = do
    ordPName <- superclassNamed ''GCompare "OrdP"
    comparepName <- classMethodNamed ordPName "comparep"
    TyConI (DataD dataCxt name bndrs _ _ _) <- reify typeName
    ordType <- applyType name bndrs
    ordExists <- isInstance' ''Ord [ordType]
    let ordDec = instanceD (cxt (map return dataCxt)) (appT (conT ''Ord) (return ordType))
            [gcompareOrderingFunction 'compare]
    ordPDec <- instanceD (cxt (map return dataCxt)) (appT (conT ordPName) (conT name))
        [gcompareOrderingFunction comparepName]
    if ordExists then return [ordPDec] else (: [ordPDec]) <$> ordDec

gcompareOrderingFunction funName = funD funName
    [clause [varP x, varP y]
        (normalB [| case gcompare $(varE x) $(varE y) of
            GLT -> LT
            GEQ -> EQ
            GGT -> GT
        |]) []]
  where
    x = mkName "x"
    y = mkName "y"

deriveOrdForDec comparepName (InstanceD _ cxt classHead _) = do
    let (_, firstParam : _) = classHeadToParams classHead
        (dataTypeName, fixedArgs) = classHeadToParams firstParam
    dataTypeInfo <- reify dataTypeName
    case dataTypeInfo of
        TyConI (DataD dataCxt name bndrs _ cons _) -> deriveOrdInstanceForType comparepName (cxt ++ dataCxt) (instanceType name fixedArgs bndrs) bndrs cons
        _ -> return []
deriveOrdForDec comparepName (DataD dataCxt name bndrs _ cons _) = deriveOrdInstance comparepName dataCxt name bndrs cons
deriveOrdForDec _ _ = return []

deriveOrdPForDec ordPName comparepName (InstanceD _ instCxt classHead _) = do
    let (_, firstParam : _) = classHeadToParams classHead
        dataTypeName = headOfType firstParam
    dataTypeInfo <- reify dataTypeName
    case dataTypeInfo of
        TyConI (DataD dataCxt _ bndrs _ cons _) -> (:[]) <$> instanceD (cxt (map return (instCxt ++ dataCxt))) (appT (conT ordPName) (return firstParam))
            [ordpFunction comparepName (changeTVFlags specifiedSpec bndrs) cons]
        _ -> return []
deriveOrdPForDec ordPName comparepName (DataD dataCxt name bndrs _ cons _) = (:[]) <$> instanceD (cxt (map return dataCxt)) (appT (conT ordPName) (conT name))
    [ordpFunction comparepName (changeTVFlags specifiedSpec bndrs) cons]
deriveOrdPForDec _ _ _ = return []

deriveOrdInstance comparepName dataCxt name bndrs cons = do
    ordType <- applyType name bndrs
    deriveOrdInstanceForType comparepName dataCxt (return ordType) bndrs cons

deriveOrdInstanceForType comparepName dataCxt ordTypeQ bndrs cons = do
    ordType <- ordTypeQ
    exists <- isInstance' ''Ord [ordType]
    if exists
        then return []
        else (:[]) <$> instanceD (cxt (map return dataCxt)) (appT (conT ''Ord) (return ordType))
            [comparepFunction 'compare comparepName (changeTVFlags specifiedSpec bndrs) cons]

ordpFunction comparepName boundVars cons
    = comparepFunction comparepName comparepName boundVars cons

comparepFunction compareName comparepName boundVars cons
    | null cons = funD compareName [clause [] (normalB [| \x y -> seq x (seq y undefined) |]) []]
    | otherwise = funD compareName (concatMap comparepClauses cons)
    where
        comparepClauses con =
            [ mainClause con
            , clause [recP conName [], wildP] (normalB [| LT |]) []
            , clause [wildP, recP conName []] (normalB [| GT |]) []
            ] where conName = nameOfCon con

        needsOrdP argType con = any ((`occursInType` argType) . nameOfBinder) (boundVars ++ varsBoundInCon con)

        mainClause con = do
            let conName = nameOfCon con
                argTypes = argTypesOfCon con
                nArgs = length argTypes

            lArgNames <- replicateM nArgs (newName "x")
            rArgNames <- replicateM nArgs (newName "y")

            clause [ conP conName (map varP lArgNames)
                   , conP conName (map varP rArgNames)
                   ]
                ( normalB $ foldr (\(lArg, rArg, argType) rest ->
                    [| case $(if needsOrdP argType con
                                then [| $(varE comparepName) $(varE lArg) $(varE rArg) |]
                                else [| compare $(varE lArg) $(varE rArg) |]) of
                        EQ -> $rest
                        o -> o
                    |])
                    [| EQ |]
                    (zip3 lArgNames rArgNames argTypes)
                ) []

gcompareFunction boundVars cons
    | null cons = funD 'gcompare [clause [] (normalB [| \x y -> seq x (seq y undefined) |]) []]
    | otherwise = funD 'gcompare (concatMap gcompareClauses cons)
    where
        -- for every constructor, first check for equality (recursively comparing
        -- arguments) then add catch-all cases; all not-yet-matched patterns are
        -- "greater than" the constructor under consideration.
        gcompareClauses con =
            [ mainClause con
            , clause [recP conName [], wildP] (normalB [| GLT |]) []
            , clause [wildP, recP conName []] (normalB [| GGT |]) []
            ] where conName = nameOfCon con

        needsGCompare argType con = any ((`occursInType` argType) . nameOfBinder) (boundVars ++ varsBoundInCon con)

        -- main clause; using the 'GComparing' monad, compare all arguments to the
        -- constructor recursively, attempting to unify type variables by recursive
        -- calls to gcompare whenever needed (that is, whenever a constructor argument's
        -- type contains a variable bound in the data declaration or in the constructor's
        -- type signature)
        mainClause con = do
            let conName = nameOfCon con
                argTypes = argTypesOfCon con
                nArgs = length argTypes

            lArgNames <- replicateM nArgs (newName "x")
            rArgNames <- replicateM nArgs (newName "y")

            clause [ conP conName (map varP lArgNames)
                   , conP conName (map varP rArgNames)
                   ]
                ( normalB
                    [| runGComparing $
                        $(doE
                            (  [ if needsGCompare argType con
                                    then bindS (conP 'Refl []) [| geq' $(varE lArg) $(varE rArg) |]
                                    else noBindS [| compare' $(varE lArg) $(varE rArg) |]
                               | (lArg, rArg, argType) <- zip3 lArgNames rArgNames argTypes
                               ]
                            ++ [ noBindS [| return GEQ |] ]
                            )
                        )
                    |]
                ) []
