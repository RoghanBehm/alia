open Token
open Lexer
open Parser
open Eval
open Resolver

let run src =
  src |> String.to_seq |> List.of_seq |> lex |> parse |> resolve StringMap.empty
  |> string_of_expr
