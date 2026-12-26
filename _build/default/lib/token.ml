type token =
  | INT of int
  | BOOL of bool
  | IDENT of string
  | LET
  | PLUS
  | MINUS
  | STAR
  | SLASH
  | LPAREN
  | RPAREN
  | TYPE
  | BANG
  | EQUALS
  | FUN
  | IN
  | IF
  | THEN
  | ELSE
  | LT
  | LTE
  | GT
  | GTE
  | END
  | EOF

let string_of_token = function
  | INT n ->
      Printf.sprintf "INT(%d)" n
  | BOOL b ->
      Printf.sprintf "BOOL(%b)" b
  | IDENT s ->
      Printf.sprintf "IDENT(%s)" s
  | LET ->
      "LET"
  | PLUS ->
      "PLUS"
  | MINUS ->
      "MINUS"
  | STAR ->
      "STAR"
  | SLASH ->
      "SLASH"
  | LPAREN ->
      "LPAREN"
  | RPAREN ->
      "RPAREN"
  | TYPE ->
      "TYPE"
  | BANG ->
      "BANG"
  | EQUALS ->
      "EQUALS"
  | FUN ->
      "FUN"
  | END ->
      "END"
  | IN ->
      "IN"
  | IF ->
      "IF"
  | THEN ->
      "THEN"
  | ELSE ->
      "ELSE"
  | LT ->
      "LT"
  | LTE ->
      "LTE"
  | GT ->
      "GT"
  | GTE ->
      "GTE"
  | EOF ->
      "EOF"

module Keywords : sig
  val of_ident : string -> token
end = struct
  module StringMap = Map.Make (String)

  let kw_map =
    StringMap.of_list
      [ ("type", TYPE)
      ; ("true", BOOL true)
      ; ("false", BOOL false)
      ; ("let", LET)
      ; ("fun", FUN)
      ; ("end", END)
      ; ("in", IN)
      ; ("if", IF)
      ; ("then", THEN)
      ; ("else", ELSE) ]

  let of_ident s =
    match StringMap.find_opt s kw_map with
    | Some token ->
        token
    | None ->
        IDENT s
end
