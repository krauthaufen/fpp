namespace Fpp.Syntax

/// Trivia is every piece of source text that is not a token: whitespace,
/// newlines, comments. Kept verbatim so trees are lossless.
type TriviaKind =
    | Whitespace
    | Newline
    | LineComment
    | BlockComment

type Trivia =
    { TriviaKind : TriviaKind
      TriviaText : string }

type TokenKind =
    | Ident
    | Keyword
    | IntLit
    | FloatLit
    | StringLit
    | CharLit
    /// Symbolic operators and punctuation-like symbols (".", ":", "|", "->", ...).
    /// The parser refines by text; the lexer stays coarse.
    | Operator
    | LParen
    | RParen
    | LBracket
    | RBracket
    | LBrace
    | RBrace
    | Comma
    | Semicolon
    | Eof
    /// A character the lexer could not classify. Never dropped — error
    /// tolerance means the tree still round-trips.
    | Unknown

/// A token owns its leading and trailing trivia (Roslyn convention: trailing
/// trivia extends up to and including the first newline; everything after
/// belongs to the next token's leading trivia). Concatenating
/// leading + text + trailing over all tokens reproduces the source exactly.
type Token =
    { Kind : TokenKind
      Text : string
      Leading : Trivia list
      Trailing : Trivia list
      /// Byte offset of Text within the source (excludes leading trivia).
      Offset : int }

module Keywords =

    let all : Set<string> =
        Set.ofList [
            "abstract"; "and"; "as"; "assert"; "base"; "begin"; "class"
            "default"; "delegate"; "do"; "done"; "downcast"; "downto"; "elif"
            "else"; "end"; "exception"; "extern"; "false"; "finally"; "fixed"
            "for"; "fun"; "function"; "global"; "if"; "in"; "inherit"; "inline"
            "interface"; "internal"; "lazy"; "let"; "match"; "member"; "module"
            "mutable"; "namespace"; "new"; "not"; "null"; "of"; "open"; "or"
            "override"; "private"; "public"; "rec"; "return"; "static"
            "struct"; "then"; "to"; "true"; "try"; "type"; "upcast"; "use"
            "val"; "void"; "when"; "while"; "with"; "yield"
        ]

    let isKeyword (s : string) : bool = Set.contains s all

module IndexTokens =

    /// Is this index the WHOLE-ARRAY slice `a.[*]`?
    ///
    /// ONE definition, because two passes ask it — `Infer` to type the index
    /// site and `Lower` to emit it — and when they disagreed the expression
    /// typed as a slice and lowered as something else.
    ///
    /// The test used to be "the only operator token is `*`", which is also
    /// true of `a.[2*i]`: that has operands around the star, but the operand
    /// tokens are not operators so they were never looked at. The index then
    /// typed as the whole ARRAY rather than an element, and
    /// `data.[2*i] <- 1.0f` was rejected with "array<float32> vs float32" —
    /// the assignment's target had become the array itself. `2*i+1` escaped
    /// because its operator list is `["*"; "+"]`.
    ///
    /// A star slice has NO OPERANDS: nothing between the brackets but the
    /// star. That is the property to test, and it cannot be confused with an
    /// arithmetic index.
    let isStarSlice (toks : Token list) : bool =
        (toks |> List.filter (fun t -> t.Kind = Operator) |> List.map (fun t -> t.Text)) = [ "*" ]
        && not (toks |> List.exists (fun t ->
                    match t.Kind with
                    | Ident | IntLit | FloatLit | StringLit | CharLit -> true
                    | _ -> false))
