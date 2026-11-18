module Compiler where

import Syntax
import Sorting
import Data.Data(Data)
import Data.Foldable(foldMap')
import Data.Generics.Uniplate.Data(transformBi)
import Data.List(transpose)
import Data.Set qualified as Set
import Data.Map.Strict qualified as Map
import Data.Text(Text)
import Data.Text qualified as Text
import Prettyprinter(vcat, indent, (<+>),
    equals, braces, parens, brackets, semi, pretty, dquotes, hardline)


type Import = Name

data Mod = Mod Name [Import] [Statement]
    deriving (Show, Data)

type IsRec = Bool

data Statement =
    Ret Expr
    | Assign IsRec Binding Expr
    | If Expr [Statement] [Statement]
        deriving (Show, Data)

data Op =
    And
    | Or
    | Eq
    | Ne
    | Le
    | Ge
    | Lt
    | Gt
    | Plus
    | Minus
    | Multiply
    | Divide
    | Modulo
    | Power
    | Concat
    deriving (Show, Data)

data Expr =
    Var Name
    | Tag Name
    | LitI Int
    | LitD Double
    | LitT Text
    | LitB Bool
    | Func [Id] [Statement]
    | Access Expr [AccessBy]
    | Call Expr [Expr]
    | ArrayLiteral [Expr]
    | RecordLiteral [(Id, Expr)]
    | Op Op Expr Expr
    | Negate Expr
        deriving (Show, Data)

-- `renameKeywords` will rename fields as well, but this could be changed to use strings instead.
-- For example, a field access `x.and` is represented as `x.and__`, but could also be `x["and"]`
data AccessBy = ByIndex Int | ByName Id
    deriving (Show, Data)

-- Render simplified language as Lua
renderLua m = render (renderLuaMod m)

renderLuaMod (Mod _ imports statements) = vcat [
    vcatMap toLuaI imports,
    hardline,
    mintercalate (hardline <> hardline) (fmap toLuaS statements),
    hardline,
    text "return {",
    indent 4 (mintercalate (text "," <> hardline) (fmap exports (getIdentifiers statements))),
    text "}",
    mempty
    ]

exports x = pretty x <+> text "=" <+> pretty x

getIdentifiers statements =
    [name.id.text | Assign _ name _ <- statements, not (isWildcard name.id.text)]

isWildcard x =
    x == "_" || Text.isPrefixOf "_v" x

toLuaI modName =
    text "local" <+> flatModName modName <+> equals
        <+> text "require" <+> toLuaPath modName

toLuaS (Assign _ (Name [] (Id "_" _)) e@(Call _ _)) =
    toLuaE e
toLuaS (Assign _ (Name [] (Id "_" _)) e) =
    "_" <+> equals <+> toLuaE e
-- Local functions need a forward declaration for recursion
-- Otherwise
-- ```
-- local fix = function(f)
--     return f(fix(f))
-- end
-- ```
-- would result in an error because `fix` is undefined
toLuaS (Assign isRec (Name [] x) e) =
    if isRec
        then vcat [text "local" <+> pretty x, pretty x <+> equals <+> toLuaE e]
        else text "local" <+> pretty x <+> equals <+> toLuaE e
toLuaS (Assign _ x _) =
    error ("Unexpected qualified name " <> showWithLocation x)
toLuaS (Ret e) =
    text "return" <+> toLuaE e
toLuaS (If e th []) = vcat [
    text "if" <+> toLuaE e <+> text "then",
    indent 4 (vcatMap toLuaS th),
    text "end"]
-- This shortcut exists for pattern matches in let expressions
toLuaS (If e [] th) = vcat [
    text "if not" <+> parens (toLuaE e) <+> text "then",
    indent 4 (vcatMap toLuaS th),
    text "end",
    mempty]
-- Render elseif
toLuaS (If e th [s@(If _ _ _)]) = vcat [
    text "if" <+> toLuaE e <+> text "then",
    indent 4 (vcatMap toLuaS th),
    text "else" <> toLuaS s]
toLuaS (If e th el) = vcat [
    text "if" <+> toLuaE e <+> text "then",
    indent 4 (vcatMap toLuaS th),
    text "else",
    indent 4 (vcatMap toLuaS el),
    text "end"]

toLuaE (Var x) = flatName x
toLuaE (Tag x) = flatName x
toLuaE (LitI i) = pretty i
toLuaE (LitD d) = prettyNumber d
toLuaE (LitT t) = prettyEscaped t
toLuaE (LitB True) = text "true"
toLuaE (LitB False) = text "false"
toLuaE (Func variables statements) = vcat [
    text "function" <> parens (commas (fmap pretty variables)),
    indent 4 (vcatMap toLuaS statements),
    text "end"]
toLuaE (Access e indices) =
    maybeParens toLuaE e <> foldMap' toLuaAccess indices
-- Add parantheses for immediate functions
-- ```
-- (function () print "Hi" end)()
-- ```
-- would be a syntax error without parentheses
toLuaE (Call e@(Func _ _) es) =
    parens (toLuaE e) <> parens (commas (fmap toLuaE es))
toLuaE (Call e es) = toLuaE e <> parens (commas (fmap toLuaE es))
toLuaE (ArrayLiteral es) = braces (commas (fmap toLuaE es))
toLuaE (RecordLiteral fields) = braces (commas (fmap toLuaFieldAssign fields))
toLuaE (Op op e1 e2) =
    maybeParens toLuaE e1 <+> toLuaOp op <+> maybeParens toLuaE e2
toLuaE (Negate e) = "-" <> maybeParens toLuaE e

toLuaAccess (ByName a) = "." <> pretty a
toLuaAccess (ByIndex i) = brackets (pretty (i + 1))

toLuaFieldAssign (identifier, expression) =
    pretty identifier <+> "=" <+> toLuaE expression

toLuaOp And = text "and"
toLuaOp Or = text "or"
toLuaOp Eq = text "=="
toLuaOp Ne = text "~="
toLuaOp Power = text "^"
toLuaOp Concat = text ".."
toLuaOp other = toOp other

toOp Lt = text "<"
toOp Gt = text ">"
toOp Le = text "<="
toOp Ge = text ">="
toOp Plus = text "+"
toOp Minus = text "-"
toOp Multiply = text "*"
toOp Divide = text "/"
toOp Modulo = text "%"
toOp other =
    error ("Bug: Operator " <> show other <> " not defined")

-- e.g. A module A.B is saved in the file A_B.lua
-- local A_B = require("A_B")
toLuaPath modName = dquotes (flatModName modName)


-- Render simplified language as Js
renderJs m = render (renderJsMod m)

renderJsMod (Mod _ imports statements) = vcat [
    vcatMap toJsI imports,
    hardline,
    mintercalate (hardline <> hardline) (fmap toJsS statements),
    hardline,
    text "export default {",
    indent 4 (mintercalate (text "," <> hardline) (fmap pretty (getIdentifiers statements))),
    text "}",
    mempty
    ]

toJsI modName =
    text "import" <+> flatModName modName <+>
        text "from" <+> toJsPath modName <> semi

toJsS (Assign _ (Name [] (Id "_" _)) e) =
    toJsE e <> semi
toJsS (Assign _ (Name [] x) e) =
    text "const" <+> pretty x <+> equals <+> toJsE e <> semi
toJsS (Assign _ x _) =
    error ("Unexpected qualified name " <> showWithLocation x)
toJsS (Ret e) =
    text "return" <+> toJsE e <> semi
toJsS (If e th []) = vcat [
    text "if" <+> parens (toJsE e) <+> text "{",
    indent 4 (vcatMap toJsS th),
    text "}"]
-- This shortcut exists for pattern matches in let expressions
toJsS (If e [] th) = vcat [
    text "if" <+> parens (text "!" <> parens (toJsE e)) <+> text "{",
    indent 4 (vcatMap toJsS th),
    text "}",
    mempty]
-- Render else if
toJsS (If e th [s@(If _ _ _)]) = vcat [
    text "if" <+> parens (toJsE e) <+> text "{",
    indent 4 (vcatMap toJsS th),
    text "}" <+> text "else" <+> toJsS s]
toJsS (If e th el) = vcat [
    text "if" <+> parens (toJsE e) <+> text "{",
    indent 4 (vcatMap toJsS th),
    text "}" <+> text "else" <+> text "{",
    indent 4 (vcatMap toJsS el),
    text "}"]

toJsE (Var x) = flatName x
toJsE (Tag x) = flatName x
toJsE (LitI i) = pretty i
toJsE (LitD d) = prettyNumber d
toJsE (LitT t) = prettyEscaped t
toJsE (LitB True) = text "true"
toJsE (LitB False) = text "false"
toJsE (Func variables statements) = vcat [
    text "function" <> parens (commas (fmap pretty variables)) <+> text "{",
    indent 4 (vcatMap toJsS statements),
    text "}"]
toJsE (Access e indices) =
    maybeParens toJsE e <> foldMap' toJsAccess indices
-- Wrapping immediate function might not be necessary in js,
-- but is also done as a convention.
toJsE (Call e@(Func _ _) es) =
    parens (toJsE e) <> parens (commas (fmap toJsE es))
toJsE (Call e es) =
    toJsE e <> parens (commas (fmap toJsE es))
toJsE (ArrayLiteral es) = brackets (commas (fmap toJsE es))
toJsE (RecordLiteral fields) = braces (commas (fmap toJsFieldAssign fields))
toJsE (Op op e1 e2) =
    maybeParens toJsE e1 <+> toJsOp op <+> maybeParens toJsE e2
toJsE (Negate e) = "-" <> maybeParens toJsE e

toJsAccess (ByName a) = "." <> pretty a
toJsAccess (ByIndex i) = brackets (pretty i)

toJsFieldAssign (identifier, expression) =
    pretty identifier <> ":" <+> toJsE expression

toJsOp And = text "&&"
toJsOp Or = text "||"
toJsOp Eq = text "==="
toJsOp Ne = text "!=="
toJsOp Concat = text "+"
-- Operator only available in new js versions
toJsOp Power = text "**"
toJsOp other = toOp other

-- js needs the leading dot for local modules
toJsPath modName = dquotes ("./" <> flatModName modName <> ".js")

-- This function is used for
-- * module level arity optimization
-- * renaming optimization
-- * keyword renaming
-- * operator inlining
-- TODO handling of imported names:
-- If they shadow another name, use full qualified name, otherwise short name
-- For example there is both, `Array.map` and `Reader.map` they become
-- `Array_map` and `Reader_map` otherwise `Array.map` just becomes `map`.
optimize arityMap keywords (Mod modName imports statements) =
    Mod modName imports
        ((transformBi (optimizeName modName)
        . transformBi (renameKeywords keywords)
        . transformBi inlineOperators
        . optimizeApplication arityMap)
            statements)

inlineOperators (Call (Var (Name ["Native"] (Id "negate" _))) [a]) = Negate a
inlineOperators (Call (Var (Name ["Native"] (Id "and" _))) [a, b]) = Op And a b
inlineOperators (Call (Var (Name ["Native"] (Id "or" _))) [a, b]) = Op Or a b
inlineOperators (Call (Var (Name ["Native"] (Id "eq" _))) [a, b]) = Op Eq a b
inlineOperators (Call (Var (Name ["Native"] (Id "ne" _))) [a, b]) = Op Ne a b
inlineOperators (Call (Var (Name ["Native"] (Id "le" _))) [a, b]) = Op Le a b
inlineOperators (Call (Var (Name ["Native"] (Id "lt" _))) [a, b]) = Op Lt a b
inlineOperators (Call (Var (Name ["Native"] (Id "ge" _))) [a, b]) = Op Ge a b
inlineOperators (Call (Var (Name ["Native"] (Id "gt" _))) [a, b]) = Op Gt a b
inlineOperators (Call (Var (Name ["Native"] (Id "plus" _))) [a, b]) = Op Plus a b
inlineOperators (Call (Var (Name ["Native"] (Id "minus" _))) [a, b]) = Op Minus a b
inlineOperators (Call (Var (Name ["Native"] (Id "multiply" _))) [a, b]) = Op Multiply a b
inlineOperators (Call (Var (Name ["Native"] (Id "divide" _))) [a, b]) = Op Divide a b
inlineOperators (Call (Var (Name ["Native"] (Id "modulo" _))) [a, b]) = Op Modulo a b
inlineOperators (Call (Var (Name ["Native"] (Id "power" _))) [a, b]) = Op Power a b
inlineOperators (Call (Var (Name ["Native"] (Id "concat" _))) [a, b]) = Op Concat a b
inlineOperators (Var (Name ["Native"] (Id "True" _))) = LitB True
inlineOperators (Var (Name ["Native"] (Id "False" _))) = LitB False
inlineOperators (Tag (Name ["Native"] (Id "True" _))) = LitB True
inlineOperators (Tag (Name ["Native"] (Id "False" _))) = LitB False
inlineOperators e = e

optimizeApplication arityMap statements =
    fmap (removeCurryS arityMap) statements

removeCurryS arityMap (Ret e) =
    Ret (removeCurryE arityMap e)
removeCurryS arityMap (Assign isRec n e) =
    Assign isRec n (removeCurryE arityMap e)
removeCurryS arityMap (If e thenBranch elseBranch) =
    If (removeCurryE arityMap e)
        (fmap (removeCurryS arityMap) thenBranch)
        (fmap (removeCurryS arityMap) elseBranch)

-- A special case for unary operators
-- for example `map negate array`
-- should become `map (\v -> negate v) array`
-- and in turn an operator
removeCurryE _ e@(Var (Name ["Native"] (Id "negate" _))) =
    createPartialApplication 1 e []
removeCurryE arityMap e@(Var v) =
    case Map.lookup v arityMap of
        Just arity | arity > 1 ->
            -- When a function is referred as a name
            -- it has to be curried as if it was applied to no arguments
            createPartialApplication arity e []
        _ -> e
removeCurryE arityMap c@(Call f originalEs) =
    case flattenCall c [] of
        (Var v, es) ->
            case Map.lookup v arityMap of
                Just arity | arity == length es ->
                    Call (Var v) (fmap (removeCurryE arityMap) es)
                Just arity | arity > length es ->
                    createPartialApplication arity (Var v) (fmap (removeCurryE arityMap) es)
                _ ->
                    Call (removeCurryE arityMap f) (fmap (removeCurryE arityMap) originalEs)
        _ -> Call (removeCurryE arityMap f) (fmap (removeCurryE arityMap) originalEs)
removeCurryE arityMap (Func vs sts) =
    Func vs (fmap (removeCurryS arityMap) sts)
removeCurryE arityMap (ArrayLiteral es) =
    ArrayLiteral (fmap (removeCurryE arityMap) es)
removeCurryE arityMap (RecordLiteral fields) =
    RecordLiteral (fmap (fmap (removeCurryE arityMap)) fields)
removeCurryE arityMap (Op o e1 e2) =
    Op o (removeCurryE arityMap e1) (removeCurryE arityMap e2)
removeCurryE _ e =
    e

createPartialApplication arity e es =
    let
        vars = nNewVars (arity - length es)
        parameters = es ++ fmap (Var . fromId) vars
        body = [Ret (Call e parameters)]
    in curryFuncSts vars body

optimizeName modName name =
    if name.qualifiers == nameToList modName
        then Name [] name.id
        else name

renameKeywords keywords identifier =
    if elem identifier.text keywords
        then Id ("__" <> identifier.text) identifier.location
        else identifier

luaKeywords :: [Text]
luaKeywords = [
    "and", "break", "do", "else", "elseif",
    "end", "false", "for", "function", "if",
    "in", "local", "nil", "not", "or",
    "repeat", "return", "then", "true", "until", "while"
    ]

jsKeywords :: [Text]
jsKeywords = [
    "break", "case", "catch", "class", "const", "continue", "debugger", "default", "delete",
    "do", "else", "export", "extends", "false", "finally", "for", "function", "if",
    "import", "in", "instanceof", "new", "null", "return", "super", "switch",
    "this", "throw", "true", "try", "typeof", "var", "void", "while", "with",
    "let", "static", "yield", "await",
    "enum", "implements", "interface", "package", "private", "protected", "public",
    -- These are not reserved words, but should not be overriden in strict mode
    "eval", "arguments"
    ]

-- Compile to simplified language
compile modDecl =
    let
        compiledDecls = foldMap' compileTop modDecl.decls
        imports = importedModules modDecl
    in Mod modDecl.name (Set.toList imports) compiledDecls

compileE (Variable v) =
    Var v
compileE (DotExpression e accessor) =
    Access (compileE e) [ByName (accessorToIdentifier accessor)]
compileE (ConstructorExpression c) =
    Var c
compileE (FunctionApplication f e) =
    Call (compileE f) [compileE e]
compileE (LambdaExpression [p] e) =
    compileLambda Func [p] e
compileE (ArrayExpression es) =
    ArrayLiteral (fmap compileE es)
compileE (LiteralExpression l) =
    compileL l
compileE e@(CaseExpression _ _) =
    immediate (compileEtoS e)
compileE e@(LetExpression _ _) =
    immediate (compileEtoS e)
compileE e@(IfExpression _ _ _) =
    immediate (compileEtoS e)
compileE e = error ("compileE does not work on " <> show e)

compileMultiLambda f alts =
    let
        ps = fmap fst alts
        vs = getOrMakeIds (transpose ps)
        err = Ret (makeError ("No pattern match in function for " <> prettyWithLocation ps))
        sts = compileMultiAlts vs [err] alts
    in f vs sts

compileLambda f ps e =
    let
        vs = getOrMakeIds (fmap return ps)
        err = Ret (makeError ("No pattern match in lambda for " <> prettyWithLocation ps))
        sts = compileMultiAlts vs [err] [(ps, e)]
    in f vs sts

-- Compiles an expression in a statement context
compileEtoS (CaseExpression (Variable (Name [] v)) alts) =
    let
        err = Ret (makeError ("No pattern match for " <> prettyWithLocation (fmap fst alts)))
    in compileAlts v [err] alts
compileEtoS (CaseExpression e alts) =
    let
        location = firstLocationInfo e
        v = locatedId location "c"
        err = Ret (makeError ("No pattern match for " <> prettyWithLocation (fmap fst alts)))
    in Assign False (fromId v) (compileE e) : compileAlts v [err] alts
compileEtoS (LetExpression decls e) =
    foldMap' compileD decls ++ compileEtoS e
compileEtoS (IfExpression c th el) =
    [If (compileE c) (compileEtoS th) (compileEtoS el)]
compileEtoS e = [Ret (compileE e)]

compileL (Number n) = LitD n
compileL (Text t) = LitT t

-- Compile top level declarations
compileTop (TypeDeclaration _ _ [c]) =
    [compileConstructor ArrayRepresentation c]
compileTop (TypeDeclaration _ _ cs) =
    fmap (compileConstructor TaggedRepresentation) cs
compileTop (RecordDeclaration _ _ recordConstructor fields) =
    [compileRecordConstructor recordConstructor fields]
compileTop (FixityDeclaration _ _ _ _) = []
-- Top level function declarations are uncurried
compileTop decl@(FunctionDeclaration x alts) =
    let isRec = elem x (getDepsD decl)
    in [Assign isRec x (compileMultiLambda Func alts)]
compileTop other = compileD other

-- Function declarations in let bindings are curried
compileD decl@(FunctionDeclaration x alts) =
    let isRec = elem x (getDepsD decl)
    in [Assign isRec x (compileMultiLambda curryFuncSts alts)]
compileD (ExpressionDeclaration (VariablePattern x) e) =
    let isRec = elem x (getDepsE e)
    in [Assign isRec x (compileE e)]
compileD (ExpressionDeclaration (Wildcard w) e) =
    [Assign False (fromId w) (compileE e)]
{-
Compile pattern matches in let expressions like
```
let
    Tuple2 a b = Tuple2 2 3
in print (toString a)
```
-}
compileD (ExpressionDeclaration p e) =
    let
        location = firstLocationInfo p
        v = locatedId location "d"
        err = Ret (makeError ("No pattern match in declaration for " <> prettyWithLocation p))
        assignments = getAssignments v [] p
        withEarlyOut = makeIf (getConditions v [] p) [] [err] <> assignments
    in Assign False (fromId v) (compileE e) : withEarlyOut
compileD (TypeSignature _ _) = []
compileD (AliasDeclaration _ _) = []
compileD other = error ("compileD does not work on " <> show other)

compileConstructor _ (c, []) =
    Assign True c (Func [] [Ret (Tag c)])
compileConstructor ArrayRepresentation (c, [_]) =
    Assign False c (Var (fromText "Native.unsafeCoerce"))
compileConstructor info (c, variables) =
    let
        getTag ArrayRepresentation = []
        getTag TaggedRepresentation = [Tag c]
        getTag rep = error ("Received representation: "
                <> show rep <> " for a non-record constructor: "
                <> showWithLocation c)

        parameters = nNewVars (length variables)
        body = [Ret (ArrayLiteral (getTag info ++ fmap (Var . fromId) parameters))]
    in Assign True c (Func parameters body)

compileRecordConstructor con fields =
    let
        parameters = fmap (accessorToIdentifier . fst) fields
        fields' = fmap (\f -> (f, Var (fromId f))) parameters
        body = [Ret (RecordLiteral fields')]
    in Assign False con (Func parameters body)

curryFuncSts [v] s = Func [v] s
curryFuncSts (v:vs) s = Func [v] [Ret (curryFuncSts vs s)]
curryFuncSts [] _ = error "Empty list given to curryFuncSts"

{-
Compiling case expressions

A case expression of the form
    case e of {p1 -> e1; p2 -> e2; ...}
is converted to if-statements as follows
    local v = e
    if matches(p1, v) then
        local a1, a2, ... = v[1], v[2][3], ...
        return e1
    end
    if matches(p2, v) then
        local a1, a2, ... = v[1], v[2][3], ...
        return e2
    end
    return error
v is a temporal variable and contains the value of expression e
a are variables appearing in the pattern p

A constructor returns an array, for example in
type Option a = None | Some a
Some is compiled as
```
local Some
Some = function(x)
    return {Some, x}
end
```
and None is compiled as
```
local None
None = function()
    return None
end
```

Matching on the pattern (Some y) compiles to
```
if isArray(v) and #v == 2 and v[1] == Some then
        local y = v[2]
        ...
    end
```
descendAccess is used to recurse deeper into the patterns.
The y in `(Some y)` could be any pattern and not only a variable.
-}
compileAlts v = foldr (\(p, e) rest ->
    let
        assignments = getAssignments v [] p
        conditions = getConditions v [] p
        s = assignments ++ compileEtoS e
    in makeIf conditions s rest)

compileMultiAlts vs = foldr (\(ps, e) rest ->
    let
        assignments = concat (zipWith (\v p -> getAssignments v [] p) vs ps)
        conditions = concat (zipWith (\v p -> getConditions v [] p) vs ps)
        s = assignments ++ compileEtoS e
    in makeIf conditions s rest)

makeIf [] s _ = s
makeIf cs s elseBranch = [If (foldr1 (Op And) cs) s elseBranch]

getOrMakeIds = getOrMakeIds' 0

getOrMakeIds' :: Int -> [[Pattern]] -> [Id]
getOrMakeIds' index (patterns:ps) =
    case extractVar patterns of
        Nothing ->
            -- Investigate if this could produce name conflicts
            prefixedId builtinLocation ("l" <> Text.show index) : getOrMakeIds' (index + 1) ps
        Just v ->
            toId v : getOrMakeIds' (index + 1) ps
getOrMakeIds' _ [] = []

extractVar [VariablePattern x] = Just x
extractVar (VariablePattern x : ps) =
    case extractVar ps of
        Just v | v == x -> Just v
        _ -> Nothing
extractVar _ = Nothing

-- `getConditions` is used for constructing a boolean expression
-- for a pattern match
getConditions v indices (AliasPattern _ p) =
    getConditions v indices p
-- Constructors without parameters are only compared by tag
getConditions v indices (ConstructorPattern _ c []) =
    [Op Eq (Access (Var (fromId v)) indices) (Tag c)]
-- Constructors with only one variable are not wrapped in an array
getConditions v indices (ConstructorPattern ArrayRepresentation _ [p]) =
    getConditions v indices p
-- Compare as array for constructors without tag
getConditions v indices (ConstructorPattern ArrayRepresentation _ ps) =
    getConditionsArray v indices ps
-- Compare as array and also the tag for constructors with tag
getConditions v indices (ConstructorPattern TaggedRepresentation c ps) =
    [makeIsArray (Access (Var (fromId v)) indices),
    -- + 1 to account for length of tag
    Op Eq (makeLength (Access (Var (fromId v)) indices)) (LitI (length ps + 1)),
    -- Compare tag
    Op Eq (Access (Var (fromId v)) (indices ++ [ByIndex 0])) (Tag c)]
    ++ descendAccess (getConditions v) indices 1 ps
-- Record constructor
getConditions v indices (ConstructorPattern (RecordRepresentation fields) _ ps) =
    descendAccess' (getConditions v) indices (fmap ByName fields) ps
getConditions v indices (ArrayPattern ps) =
    getConditionsArray v indices ps
getConditions v indices (LiteralPattern l) =
    [Op Eq (Access (Var (fromId v)) indices) (compileL l)]
getConditions _ _ (Wildcard _) = []
getConditions _ _ (VariablePattern _) = []
getConditions _ _ p = error ("getConditions on " <> showWithLocation p)

getConditionsArray v indices ps =
    [makeIsArray (Access (Var (fromId v)) indices),
    Op Eq (makeLength (Access (Var (fromId v)) indices)) (LitI (length ps))]
    ++ descendAccess (getConditions v) indices 0 ps

-- `getAssignments` is used for creating a series of assignments
-- to extract the values of a pattern match
getAssignments v [] (VariablePattern (Name [] x)) | v == x =
    []
getAssignments v indices (VariablePattern x) =
    [Assign False x (Access (Var (fromId v)) indices)]
getAssignments v indices (AliasPattern x p) =
    Assign False x (Access (Var (fromId v)) indices):getAssignments v indices p
-- Identity constructor
getAssignments v indices (ConstructorPattern ArrayRepresentation _ [p]) =
    getAssignments v indices p
-- Untagged constructor
getAssignments v indices (ConstructorPattern ArrayRepresentation _ ps) =
    descendAccess (getAssignments v) indices 0 ps
-- Tagged constructor
getAssignments v indices (ConstructorPattern TaggedRepresentation _ ps) =
    descendAccess (getAssignments v) indices 1 ps
-- Record constructor
getAssignments v indices (ConstructorPattern (RecordRepresentation fields) _ ps) =
    descendAccess' (getAssignments v) indices (fmap ByName fields) ps
getAssignments v indices (ArrayPattern ps) =
    descendAccess (getAssignments v) indices 0 ps
getAssignments _ _ (LiteralPattern _) = []
getAssignments _ _ (Wildcard _) = []
getAssignments _ _ p = error ("getAssignments on " <> showWithLocation p)

-- `descendAccess` is used to recurse into the fields of a constructor
-- or the elements of an array
descendAccess f previousIndices offset ps =
    descendAccess' f previousIndices (fmap ByIndex [offset .. offset + length ps]) ps

descendAccess' f previousIndices indices ps =
    mconcat (zipWith (\i p -> f (previousIndices ++ [i]) p) indices ps)

immediate statements = Call (Func [] statements) []


makeError s = Call (Var (fromText "Native.error")) [LitT (render s)]
makeIsArray a = Call (Var (fromText "Native.isArray")) [a]
makeLength a = Call (Var (fromText "Native.length")) [a]

vcatMap f x = vcat (fmap f x)

flattenCall (Call f [e]) es =
    flattenCall f (e:es)
flattenCall e es = (e, es)

captureArity modDecl =
    captureFunctionArity modDecl
    <> captureConstructorArity modDecl
    <> captureSignatureArity modDecl
    <> captureRecordArity modDecl

captureFunctionArity modDecl =
    Map.fromList [(x, identical (fmap (length . fst) alts)) | FunctionDeclaration x alts <- modDecl.decls]

captureConstructorArity modDecl =
    Map.fromList (concat [fmap (fmap length) cs | TypeDeclaration _ _ cs <- modDecl.decls])

captureRecordArity modDecl =
    Map.fromList ([(recordConstructor, length fields) | RecordDeclaration _ _ recordConstructor fields <- modDecl.decls])

captureSignatureArity modDecl =
    Map.fromList (concat [getArityFromType x ty | TypeSignature x ty <- modDecl.decls])

getArityFromType x ty@(TypeArrow _ _) =
    let l = countArrows ty
    in [(x, l)]
getArityFromType x (ForAll _ ty) = getArityFromType x ty
getArityFromType _ _ = []

countArrows (ForAll _ ty) = countArrows ty
countArrows (TypeArrow _ ty) = 1 + countArrows ty
countArrows _ = 0

-- Helper for nested operators
maybeParens f e =
    case e of
        Op _ _ _ -> parens (f e)
        Negate _ -> parens (f e)
        _ -> f e
