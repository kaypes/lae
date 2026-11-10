module Lae.EditorDiagnostics.Program

open System
open System.Text
open System.Text.Json
open Lae.Core

[<EntryPoint>]
let main _ =
    Console.InputEncoding <- Encoding.UTF8
    Console.OutputEncoding <- Encoding.UTF8

    let reply =
        match Parser.parse (Console.In.ReadToEnd()) with
        | Ok _ -> null
        | Error diagnostic ->
            box
                {|
                    code = diagnostic.Code
                    message = diagnostic.Message
                    hint = Option.toObj diagnostic.Hint
                    span = diagnostic.Span
                |}

    Console.WriteLine(JsonSerializer.Serialize(reply))
    0
