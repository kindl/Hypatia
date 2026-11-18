module Aliases where

import Syntax
import Data.Generics.Uniplate.Data(transformBiM)
import Data.Map.Strict(fromList, lookup)
import Control.Monad((>=>))
import Prelude hiding (lookup)


aliasConstructors aliasTable =
    let
        f e@(ConstructorExpression c) =
            case lookup c aliasTable of
                Nothing -> Right e
                Just found -> aliasToExpression c found
        f e = Right e

        g e@(ConstructorPattern _ c ps) =
            case lookup c aliasTable of
                Nothing -> Right e
                Just found -> aliasToPattern c ps found
        g e = Right e

        h e@(TypeConstructor c) =
            case lookup c aliasTable of
                Nothing -> Right e
                Just found -> aliasToType c found
        h e = Right e
    in transformBiM f >=> transformBiM g >=> transformBiM h

aliasOperators aliases =
    let
        f (NegationExpression e) =
            Right (FunctionApplication (Variable (fromText "Native.negate")) e)
        f (OperatorExpression a op b) =
            fmap (\al -> makeOpApp al a b) (findAlias op aliases)
        f (Variable x) | isOperator x =
            fmap Variable (findAlias x aliases)
        f (ConstructorExpression c) | isOperator c =
            fmap ConstructorExpression (findAlias c aliases)
        f e = Right e

        g (OperatorPattern a op b) =
            fmap (\al -> makeOpPatCon al a b) (findAlias op aliases)
        g (ConstructorPattern info c ps) | isOperator c =
            fmap (\op -> ConstructorPattern info op ps) (findAlias c aliases)
        g p = Right p

        h (TypeOperator a op b) =
            fmap (\al -> makeOpTypCon al a b) (findAlias op aliases)
        h (TypeConstructor c) | isOperator c =
            fmap TypeConstructor (findAlias c aliases)
        h t = Right t
    in transformBiM f >=> transformBiM g >=> transformBiM h

aliasOperatorsMod modDecl@(ModuleDeclaration modName imports decls) =
    let
        aliases = captureOperatorAliases modDecl

        k (FunctionDeclaration op alts) | isOperator op =
            fmap (\al -> FunctionDeclaration al alts) (findAlias op aliases)
        k (ExpressionDeclaration (VariablePattern op) e) | isOperator op =
            fmap (\al -> ExpressionDeclaration (VariablePattern al) e) (findAlias op aliases)
        k (TypeSignature op t) | isOperator op =
            fmap (flip TypeSignature t) (findAlias op aliases)
        k (TypeDeclaration op vars constructors) =
            liftA2 (\aliases' constructors' -> TypeDeclaration aliases' vars constructors')
                (findConstructorOp aliases op)
                (traverse (firstA (findConstructorOp aliases)) constructors)
        k (RecordDeclaration tyOp vars op constructors) =
            liftA2 (\tyOp' op' -> RecordDeclaration tyOp' vars op' constructors)
                (findConstructorOp aliases tyOp)
                (findConstructorOp aliases op)
        k d = Right d
    in fmap (ModuleDeclaration modName imports) (traverse k decls)

findConstructorOp aliases op | isOperator op = do
    alias <- findAlias op aliases
    if isConstructor alias
        then Right alias
        else Left (renderWithLocation op
            <> " with alias " <> renderWithLocation alias
            <> " is not a constructor")
findConstructorOp _ op = Right op

captureAliases modDecl =
    fromList [(v, alias) | AliasDeclaration v alias <- modDecl.decls]

captureOperatorAliases modDecl =
    fromList [(op, alias) | FixityDeclaration _ _ op alias <- modDecl.decls]

-- TODO allow forall?
-- this would be clear for types but not for patterns
aliasToType original (TypeApplication t1 t2) =
    liftA2 TypeApplication (aliasToType original t1) (aliasToType original t2)
aliasToType original (TypeConstructor c) =
    Right (TypeConstructor (switchLocation original c))
aliasToType _ other = Left ("Cannot convert " <> renderWithLocation other <> " to a type")

aliasToExpression original (TypeApplication t1 t2) =
    liftA2 FunctionApplication (aliasToExpression original t1) (aliasToExpression original t2)
aliasToExpression original (TypeConstructor c) =
    Right (ConstructorExpression (switchLocation original c))
aliasToExpression _ other = Left ("Cannot convert " <> renderWithLocation other <> " to an expression")

aliasToPattern original ps t = case typeApplicationToList t of
    (TypeConstructor c:ts) -> do
        patterns <- traverse (aliasToPattern original []) ts
        return (ConstructorPattern TaggedRepresentation (switchLocation original c) (patterns <> ps))
    other -> Left ("Cannot convert " <> renderWithLocation other <> " to a pattern")

-- finds alias e.g. eq for == but preserves location info
findAlias name m = do
    alias <- findEither name m
    return (switchLocation name alias)

switchLocation original name =
    let originalLocation = original.id.location
    in Name name.qualifiers (Id name.id.text originalLocation)
