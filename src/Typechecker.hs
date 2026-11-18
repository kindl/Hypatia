module Typechecker where

import Prelude hiding (lookup)
import Syntax
import Data.Word(Word64)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.List(unsnoc)
import Data.Maybe(fromJust)
import Data.Map.Strict(Map, fromList, insert, foldrWithKey, lookup, singleton)
import Data.Set qualified as Set
import Data.Monoid(getAp)
import Control.Monad.Trans.Reader(ReaderT(ReaderT), runReaderT, asks, local)
import Control.Monad.Trans.Class(lift)
import Control.Monad(when, unless, zipWithM)
import Data.IORef(readIORef, newIORef, modifyIORef', IORef)
import Data.Generics.Uniplate.Data(universe, para, descend, transformM)
import Data.Foldable(traverse_, foldMap')
import Control.Exception(onException)
import Control.Applicative((<|>))
import Prettyprinter(pretty)

type Environment = Map Name Type

type Substitution = Map Id Type

data TypecheckerState = TypecheckerState {
    environment :: Environment,
    supply :: IORef Word64,
    substitution :: IORef Substitution
}

type Typechecker a = ReaderT TypecheckerState IO a

typecheckModule env modDecl = do
    r <- newIORef 0
    s <- newIORef mempty
    Text.putStrLn ("Typechecking module " <> render (pretty modDecl.name))
    runReaderT (inferModule modDecl) (TypecheckerState env r s)

inferModule (ModuleDeclaration _ _ decls) = do
    constructors <- getAp (foldMap' gatherConstructor decls)
    signatures <- getAp (foldMap' gatherTypeSig decls)

    let consAndSigs = constructors <> signatures
    binds <- with consAndSigs (inferDecls generalize decls)

    sanitySkolemCheck binds
    sanityFreeVariableCheck binds

    return (consAndSigs <> binds)

-- Skolem variables are caught earlier,
-- so this check is redundant, but makes sure
-- that no skolem variables make it to the top level
sanitySkolemCheck = traverseWithKey_ (\k v ->
    let s = skolems v
    in unless (null s)
        (fail ("Bug: " <> showWithLocation k <> " leaked skolems " <> showSetWithLocation s)))

sanityFreeVariableCheck = traverseWithKey_ (\k v ->
    let vs = freeVars v
    in unless (null vs)
        (fail ("Bug: " <> showWithLocation k <> " leaked free variable " <> showSetWithLocation vs)))

traverseWithKey_ f = foldrWithKey (\k v r -> f k v *> r) (pure ())

-- Typecheck Expressions
typecheck :: Expression -> Type -> Typechecker ()
typecheck (LiteralExpression lit) ty =
    typecheckLiteral lit ty
typecheck (Variable x) ty =
    typecheckVar x ty
typecheck (ConstructorExpression c) ty =
    typecheckVar c ty
typecheck (FunctionApplication f e) ty = do
    alpha <- newTyVar
    typecheck f (TypeArrow alpha ty)
    typecheck e alpha
typecheck (DotExpression e accessor) ty = do
    alpha <- newTyVarAt accessor.id.location
    typecheckVar accessor (TypeArrow alpha ty)
    typecheck e alpha
typecheck (CaseExpression expr alts) ty = do
    let location = firstLocationInfo (fmap fst alts)
    patternTy <- newTyVarAt location
    traverse_ (uncurry (typecheckAlt patternTy ty)) alts
    typecheck expr patternTy
typecheck (LambdaExpression ps e) ty =
    typecheckLambda ps e ty
typecheck (LetExpression decls e) ty = do
    signatures <- getAp (foldMap' gatherTypeSig decls)
    binds <- with signatures (inferDecls return decls)
    with (signatures <> binds) (typecheck e ty)
typecheck (IfExpression condtition thenBranch elseBranch) ty = do
    typecheck condtition (TypeConstructor (fromText "Native.Bool"))
    typecheck thenBranch ty
    typecheck elseBranch ty
typecheck (ArrayExpression es) ty = do
    elementTy <- newTyVar
    traverse_ (flip typecheck elementTy) es
    let arrayType = TypeApplication (TypeConstructor (fromText "Native.Array")) elementTy
    unify arrayType ty
typecheck other _ = fail ("Cannot typecheck expression " <> show other)

typecheckVar x ty = do
    env <- readEnv
    scheme <- mfind x env
    instantiated <- deepInstantiate scheme
    subsumeWithInfo x instantiated ty

typecheckLambda ps e s@(ForAll _ _) = do
    (skolVars, ty) <- skolemise s
    typecheckLambda ps e ty
    subst <- readSubst
    env <- readEnv
    let escVars = skolems s <> foldMap' (skolems . apply subst) env
    let escaped = Set.intersection escVars (Set.fromList skolVars)
    unless (null escaped) (fail ("Escape check lambda:\n"
        <> showSetWithLocation escaped <> "\nescaped when checking function\n"
        <> showWithLocation ps <> " -> ... against\n" <> showWithLocation s))
-- A shortcut that avoids generating new type variables
typecheckLambda [p] e (TypeArrow patternTy resultTy) =
    typecheckAlt patternTy resultTy p e
typecheckLambda [p] e ty = do
    let location = firstLocationInfo p
    patternTy <- newTyVarAt location
    resultTy <- newTyVarAt location
    typecheckAlt patternTy resultTy p e
    subsumeWithInfo p (TypeArrow patternTy resultTy) ty
typecheckLambda ps _ _ =
    fail ("Lambda with patterns " <> show ps <> " was not curried")

typecheckFunDecl alts scheme@(ForAll _ _) = do
    (skolVars, ty) <- skolemise scheme
    typecheckFunDecl alts ty
    subst <- readSubst
    env <- readEnv
    let escVars = skolems scheme <> foldMap' (skolems . apply subst) env
    let escaped = Set.intersection escVars (Set.fromList skolVars)
    unless (null escaped) (fail ("Escape check function declaration:\n"
        <> showSetWithLocation escaped <> "\nescaped when checking function declaration\n"
        <> "\nagainst\n" <> showWithLocation scheme))
typecheckFunDecl alts ty =
    traverse_ (\(ps, e) -> typecheck (curryLambda ps e) ty) alts

typecheckAlt patternTy expressionTy pat expr = do
    binds <- typecheckPattern pat patternTy
    with (fromList binds) (typecheck expr expressionTy)

{-
Typecheck Constructors
Capture the signature of all constructors from a type declaration
For example
```
type Vector a = Vec2 a a | Vec3 a a a
```
becomes
```
Vec2 : forall a. a -> a -> Vector a
Vec3 : forall a. a -> a -> a -> Vector a
```

`Vec2` is a constructor and `Vector` a type constructor
-}
gatherConstructor (TypeDeclaration tyIdent vars constructors) = do
    vars' <- toSetUniqueM vars
    let resultTy = TypeConstructor tyIdent
    let tyCon = foldl' TypeApplication resultTy (fmap TypeVariable vars)
    fmap fromList (traverse (traverse (constructorToType tyCon vars')) constructors)
gatherConstructor (RecordDeclaration tyIdent vars recordConstructor fields) = do
    vars' <- toSetUniqueM vars
    let resultTy = TypeConstructor tyIdent
    let tyCon = foldl' TypeApplication resultTy (fmap TypeVariable vars)
    let fieldTypes = fmap snd fields
    recordConstructorTy <- constructorToType tyCon vars' fieldTypes
    -- Creates fields as `.field1 : RecordName -> ty1`
    let accessorTypes = fmap (gatherAccessor resultTy) fields
    return (fromList ((recordConstructor, recordConstructorTy):accessorTypes))
gatherConstructor _ = pure mempty

gatherAccessor recordType (field, fieldType) =
    (field, TypeArrow recordType fieldType)

-- Convert a constructor declaration to a type
-- Example for variable scope checks:
-- fails type W = Wrapped (a -> a)
-- works type W a = Wrapped (a -> a)
-- works type W = Wrapped (forall a. a -> a)
constructorToType tyCon vars tys =
    let
        constructorTy = makeForAll vars (foldr TypeArrow tyCon tys)
        frees = freeVars constructorTy
    in if null frees
        then pure constructorTy
        else fail ("Constructor type variables " <> showSetWithLocation frees <> " have no definition")

-- When the signature has an outer forall, then all variables
-- inside the signature have to be bound.
-- A signature without explicit forall like
-- `head : List a -> a`
-- becomes `forall a. List a -> a`
gatherTypeSig (TypeSignature name ty@(ForAll _ _)) =
    let frees = freeVars ty
    in if null frees
        then pure (singleton name ty)
        else fail ("Type signature " <> showWithLocation name <>
            " has following variables " <> showSetWithLocation frees <> " without definition")
gatherTypeSig (TypeSignature name ty) =
    pure (singleton name (makeForAll (freeVars ty) ty))
gatherTypeSig _ = pure mempty

-- Assumes that the let bindings are already sorted
-- Let bindings have to be sorted for the translation anyway
inferDecls gen =
    foldr (inferDecl gen) (return mempty)

-- A version of onException that works with ReaderT
onException' a b =
    ReaderT (\s -> onException (runReaderT a s) b)

inferDecl gen (FunctionDeclaration var alts) next = do
    env <- readEnv
    ty <- mfind var env <|> newTyVarAt var.id.location
    let binds' = fromList [(var, ty)]
    with binds' (typecheckFunDecl alts ty)
    typecheckNextWith gen binds' next
inferDecl gen (ExpressionDeclaration (VariablePattern var) e) next = do
    env <- readEnv
    ty <- mfind var env <|> newTyVarAt var.id.location
    let binds' = fromList [(var, ty)]
    with binds' (typecheck e ty)
    typecheckNextWith gen binds' next
inferDecl gen (ExpressionDeclaration p e) next = do
    let location = firstLocationInfo p
    ty <- newTyVarAt location
    binds <- typecheckPattern p ty
    let binds' = fromList binds
    with binds' (typecheck e ty)
    typecheckNextWith gen binds' next
inferDecl _ _ next = next

-- It is fine, that binds contains signatures,
-- because they will not be changed by gen.
-- gatherTypeSig already ensures that all free variables
-- are wrapped in a forall.
-- For LetExpressions gen is just 'return',
-- meaning let expressions are not generalized
typecheckNextWith gen binds next = do
    generalized <- traverse gen binds

    nextTys <- with generalized next
    return (generalized <> nextTys)

-- Typecheck Patterns
typecheckPattern (VariablePattern x) ty = do
    return [(x, ty)]
typecheckPattern (AliasPattern x p) ty = do
    binds <- typecheckPattern p ty
    return ((x, ty):binds)
typecheckPattern (Wildcard _) _ =
    return mempty
typecheckPattern (LiteralPattern l) ty = do
    typecheckLiteral l ty
    return mempty
typecheckPattern (ConstructorPattern _ c ps) ty = do
    env <- readEnv
    scheme <- mfind c env
    consTy <- instantiate scheme

    let (consTys, resultTy) = fromJust (unsnoc (arrowsToList consTy))

    when (length ps /= length consTys)
        (fail ("Constructor " <> showWithLocation c
            <> " was given wrong number of arguments"))
    binds <- zipWithM typecheckPattern ps consTys
    unifyWithInfo c resultTy ty
    return (mconcat binds)
typecheckPattern (ArrayPattern ps) ty = do
    let location = firstLocationInfo ps
    elementTy <- newTyVarAt location
    binds <- traverse (\p -> typecheckPattern p elementTy) ps
    let arrayType = TypeApplication (TypeConstructor (fromText "Native.Array")) elementTy
    unifyWithInfo ps arrayType ty
    return (mconcat binds)
typecheckPattern other _ =
    fail ("Cannot typecheck pattern " <> showWithLocation other)

-- Typecheck Literals
typecheckLiteral (Number _) ty =
    unify (TypeConstructor (fromText "Native.Number")) ty
typecheckLiteral (Text _) ty =
    unify (TypeConstructor (fromText "Native.Text")) ty

-- Unification
unify x y = do
    subst <- readSubst
    unify' (apply subst x) (apply subst y)

-- Wrap unification to give more info
wrapWithInfo errInfo action =
    onException' action (Text.putStrLn ("When typechecking " <> renderWithLocation errInfo))

unifyWithInfo errInfo ty1 ty2 =
    wrapWithInfo errInfo (unify ty1 ty2)

unify' (SkolemConstant x) (SkolemConstant y) | x == y = return ()
unify' (TypeVariable x) (TypeVariable y) | x == y = return ()
unify' (TypeConstructor a) (TypeConstructor b) | a == b = return ()
-- When unifying, no higher rank type should appear
unify' s@(ForAll _ _) ty =
    fail ("Cannot unify scheme:\n" <> showWithLocation s <> "\nand\n" <> showWithLocation ty)
unify' ty s@(ForAll _ _) =
    fail ("Cannot unify:\n" <> showWithLocation ty <> "\nand scheme\n" <> showWithLocation s)
unify' (TypeVariable x) ty = unifyVar x ty
unify' ty (TypeVariable x) = unifyVar x ty
unify' (TypeApplication f1 e1) (TypeApplication f2 e2) = do
-- After unifying f1 and f2 the substitution might have changed.
-- Therefore, unify is used instead of unify'
    unify' f1 f2 *> unify e1 e2
unify' (TypeArrow a1 b1) (TypeArrow a2 b2) =
    unify' a1 a2 *> unify b1 b2
unify' a b =
    fail ("Cannot unify:\n" <> showWithLocation a <> "\nand\n" <> showWithLocation b)

unifyVar x ty = if occurs x ty
    then fail ("Occurs check: " <> showWithLocation x <> " occurs in " <> showWithLocation ty)
    else insertSubst x ty

-- Does a type variable occur in a type?
occurs x ty = Set.member x (freeVars ty)

-- substitute bound variables with unification variables
apply subst (ForAll vs ty) =
    let filteredSubst = differenceKeys subst vs
    in ForAll vs (apply filteredSubst ty)
-- TODO investigate infinite loop
-- sometimes the typechecker looped infinitely
-- substituting a variable again and again
-- it is not clear why this happens
-- as this should be caught in the occurs check
apply subst ty@(TypeVariable x) =
    maybe ty (\ty2 -> case ty2 of
            -- do not substitute if the variable
            -- would be substituted with itself
            TypeVariable y | x == y -> ty2
            _ -> apply subst ty2) (lookup x subst)
apply subst ty = descend (apply subst) ty

-- Environment
readEnv = asks (.environment)

insertSubst k v = do
    r <- asks (.substitution)
    lift (modifyIORef' r (insert k v))

readSubst = do
    r <- asks (.substitution)
    lift (readIORef r)

with binds = local (\state ->
    TypecheckerState (binds <> state.environment) state.supply state.substitution)

-- Type Variables
newUnique = do
    r <- asks (.supply)
    lift (modifyIORef' r succ >> readIORef r)

newTyVarAt location = fmap TypeVariable (newUniqueName location)

newTyVar = newTyVarAt builtinLocation

newUniqueName location = fmap (prefixedId location . Text.show) newUnique

-- extract skolem constants
skolems ty = Set.fromList [c | SkolemConstant c <- universe ty]

-- extract free variables
freeVars ty =
    let
        f (ForAll vars _) cs = Set.difference (mconcat cs) (Set.fromList vars)
        f (TypeVariable v) _ = Set.singleton v
        f _ cs = mconcat cs
    in para f ty

generalize ty = do
    subst <- readSubst
    let ty' = apply subst ty
    env <- readEnv
    let envVars = foldMap' (freeVars . apply subst) env
    let qualVars = Set.difference (freeVars ty') envVars
    return (makeForAll qualVars ty')

instantiate (ForAll vars ty) = do
    subst <- traverse (\x -> fmap (\t -> (x, t)) (newTyVarAt x.location)) vars
    return (apply (fromList subst) ty)
instantiate ty = return ty

-- TODO: find better solution
-- Deep instantiation is a bandaid for typing functions like
-- `map3 map2 f a1 a2 a3 = map2 identity (map2 f a1 a2) a3`
-- However, it leads to programs being accepted that should not be,
-- for example `runST (newSTRef 0)`
deepInstantiate ty = transformM instantiate ty

subsumeWithInfo errInfo ty1 ty2 =
    wrapWithInfo errInfo (subsume ty1 ty2)

subsume x y = do
    subst <- readSubst
    subsume' (apply subst x) (apply subst y)

{-
This typechecker roughly follows the tutorial of
"Practical type inference for arbitrary-rank types"
However, subsumption was kept simple with the intention to
complete it when needed.
Meanwhile, the ghc proposal "Simplify subsumption" proposed
to keep subsumption simple anyway
-}
subsume' scheme1 scheme2@(ForAll _ _) = do
    (skolVars, ty) <- skolemise scheme2
    subsume' scheme1 ty
    subst <- readSubst
    let escVars = skolems (apply subst scheme1) <> skolems (apply subst scheme2)
    let escaped = Set.intersection escVars (Set.fromList skolVars)
    unless (null escaped) (fail ("Escape check: " <> showSetWithLocation escaped
        <> "\nescaped when subsuming\n" <> showWithLocation scheme1
        <> "\nand\n" <> showWithLocation scheme2))
subsume' scheme@(ForAll _ _) t2 = do
    t1 <- instantiate scheme
    subsume' t1 t2
subsume' t1 t2 = unify' t1 t2

-- Normalizes foralls
-- forall a. forall b. t becomes forall a b. t
-- forall a a. t becomes forall a. t
makeForAll tvs1 (ForAll tvs2 ty) =
    makeForAll (tvs1 <> Set.fromList tvs2) ty
makeForAll tvs ty =
    if null tvs then ty else ForAll (Set.toAscList tvs) ty

skolemise (ForAll vars ty) = do
    skolVars <- traverse (newUniqueName . (.location)) vars
    let subs = fromList (zip vars (fmap SkolemConstant skolVars))
    return (skolVars, apply subs ty)
skolemise ty = return ([], ty)
