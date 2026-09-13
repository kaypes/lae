namespace Lae.Core

open Lae.Core.Diagnostics

module Ast =

    [<RequireQualifiedAccess>]
    type BinOp =
        | Add
        | Sub
        | Mul
        | Div
        | FloorDiv
        | Mod
        | Eq
        | NotEq
        | Lt
        | LtEq
        | Gt
        | GtEq
        | In
        | And
        | Or

    [<RequireQualifiedAccess>]
    type UnaryOp =
        | Neg
        | Not
        | AddrOf
        | Deref

    [<RequireQualifiedAccess>]
    type AssignOp =
        | Assign
        | AddAssign
        | SubAssign
        | MulAssign
        | DivAssign
        | FloorDivAssign
        | ModAssign

    type CallArg =
        | Positional of Expr
        | Named of name: string * value: Expr * span: SourceSpan

    and Expr =
        | ENum of float * SourceSpan
        | EBool of bool * SourceSpan
        | EString of string * SourceSpan
        | ENull of SourceSpan
        | EVar of string * SourceSpan
        | EUnary of UnaryOp * Expr * SourceSpan
        | EBinOp of BinOp * Expr * Expr * SourceSpan
        | ERange of Expr * Expr * SourceSpan
        | ECall of callee: Expr * args: CallArg list * SourceSpan
        | EIndex of target: Expr * index: Expr * SourceSpan
        | EFieldAccess of target: Expr * field: string * SourceSpan
        | EVectorLiteral of Expr list * SourceSpan

    type TypeAnnotation =
        | TName of name: string * span: SourceSpan
        | TPointer of inner: TypeAnnotation * span: SourceSpan

    type ParamDecl =
        {
            Name: string
            TypeAnnotation: TypeAnnotation option
            Span: SourceSpan
        }

    type StructFieldDecl =
        {
            Name: string
            TypeAnnotation: TypeAnnotation option
            DefaultValue: Expr option
            Span: SourceSpan
        }

    type Stmt =
        | SAssign of target: Expr * typeAnnotation: TypeAnnotation option * op: AssignOp * value: Expr * SourceSpan
        | SConst of name: string * typeAnnotation: TypeAnnotation option * value: Expr * SourceSpan
        | SExpr of Expr * SourceSpan
        | SIf of branches: (Expr * Stmt list * SourceSpan) list * elseBranch: Stmt list option * SourceSpan
        | SWhile of cond: Expr * body: Stmt list * SourceSpan
        | SForRange of
            varName: string *
            startExpr: Expr *
            endExpr: Expr *
            stepExpr: Expr option *
            body: Stmt list *
            SourceSpan
        | SForEach of varName: string * iterable: Expr * body: Stmt list * SourceSpan
        | SFuncDecl of
            name: string *
            parameters: ParamDecl list *
            returnType: TypeAnnotation option *
            body: Stmt list *
            SourceSpan
        | SStructDecl of name: string * fields: StructFieldDecl list * SourceSpan
        | SReturn of value: Expr option * guard: Expr option * SourceSpan
        | SBreak of guard: Expr option * SourceSpan
        | SContinue of guard: Expr option * SourceSpan

    type Program = { Statements: Stmt list }

    module Expr =
        let span =
            function
            | ENull location
            | ENum(_, location)
            | EBool(_, location)
            | EString(_, location)
            | EVar(_, location)
            | EUnary(_, _, location)
            | EBinOp(_, _, _, location)
            | ERange(_, _, location)
            | ECall(_, _, location)
            | EIndex(_, _, location)
            | EFieldAccess(_, _, location)
            | EVectorLiteral(_, location) -> location

    module Stmt =
        let span =
            function
            | SAssign(_, _, _, _, location)
            | SConst(_, _, _, location)
            | SExpr(_, location)
            | SIf(_, _, location)
            | SWhile(_, _, location)
            | SForRange(_, _, _, _, _, location)
            | SForEach(_, _, _, location)
            | SFuncDecl(_, _, _, _, location)
            | SStructDecl(_, _, location)
            | SReturn(_, _, location)
            | SBreak(_, location)
            | SContinue(_, location) -> location
