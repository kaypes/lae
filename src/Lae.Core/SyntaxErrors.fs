namespace Lae.Core

module internal SyntaxErrors =
    exception Expected of int list
    exception InvalidProduction of Diagnostics.Diagnostic
