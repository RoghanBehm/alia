open Token
open Lexer
open Parser
open Eval

let run src =
  src |> String.to_seq |> List.of_seq |> lex |> parse |> eval StringMap.empty
