module Main

[<JsImport>]
extern let setText : string -> string -> int

setText "greeting" (Shout.loud "hello") |> ignore
