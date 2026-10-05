module Shout

[<JsImport>]
extern let shoutJs : string -> string

let loud (s : string) : string = shoutJs s
