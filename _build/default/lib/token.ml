type token =
  | INT of int
  | IDENT of string
  | PLUS
  | MINUS
  | STAR
  | SLASH
  | LESS
  | LPAREN
  | RPAREN
  | TYPE
  | BANG
  | EQUALS
  | EOF

module Keywords : sig
  val of_ident : string -> token
end = struct
  module StringMap = Map.Make (String)

  let kw_map = StringMap.of_list [("type", TYPE)]

  let of_ident s =
    match StringMap.find_opt s kw_map with
    | Some token ->
        token
    | None ->
        IDENT s
end
