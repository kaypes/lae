namespace Lae.Core

open Lae.Core.Memory

module Builtins =

    /// Injectable output sink so Lae.Core never performs direct console I/O (T-01-01).
    type BuiltinOutputSink = string -> unit

    type BuiltinContext =
        { OutputSink: BuiltinOutputSink option }

    [<RequireQualifiedAccess>]
    module BuiltinContext =
        let empty: BuiltinContext = { OutputSink = None }

    /// Formats arguments for `imprima(...)` using CultureInfo.InvariantCulture and dispatches to the injected sink.
    let evalImprima (args: Value list) (ctx: BuiltinContext) : string =
        let line = args |> List.map formatValue |> String.concat " "
        ctx.OutputSink |> Option.iter (fun sink -> sink line)
        line
