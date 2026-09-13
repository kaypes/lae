namespace Lae.Core

module Builtins =

    /// Injectable output sink so Lae.Core never performs direct console I/O (T-01-01).
    type BuiltinOutputSink = string -> unit

    type BuiltinContext =
        { OutputSink: BuiltinOutputSink option }

    [<RequireQualifiedAccess>]
    module BuiltinContext =
        let empty: BuiltinContext = { OutputSink = None }
