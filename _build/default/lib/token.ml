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
  | LT
  | LTE
  | GT
  | GTE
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
      [("type", TYPE); ("true", BOOL true); ("false", BOOL false); ("let", LET)]

  let of_ident s =
    match StringMap.find_opt s kw_map with
    | Some token ->
        token
    | None ->
        IDENT s
end
