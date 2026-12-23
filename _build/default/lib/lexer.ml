open Token

open struct
  module StringMap = Map.Make (String)

  let kw_map = StringMap.of_list [("type", TYPE)]
end

let of_ident s =
  match StringMap.find_opt s kw_map with Some token -> token | None -> IDENT s

let implode chars = String.of_seq (List.to_seq chars)

exception LexError of string

module StringMap = Map.Make (String)

let rec span p xs =
  match xs with
  | [] ->
      ([], [])
  | x :: xs ->
      if p x then
        let l, r = span p xs in
        (x :: l, r)
      else ([], x :: xs)

let is_num = function '0' .. '9' -> true | _ -> false

let is_alpha = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false

let is_alpha_num x = is_alpha x || is_num x

let lex_ident xs =
  let id, r = span is_alpha_num xs in
  let s = implode id in
  match StringMap.find_opt s kw_map with
  | Some token ->
      (token, r)
  | None ->
      (IDENT s, r)

let lex_num xs =
  let num, r = span is_num xs in
  let s = implode num in
  let i_num = int_of_string s in
  (INT i_num, r)

let lex_other = function
  | '*' :: xs ->
      (STAR, xs)
  | '+' :: xs ->
      (PLUS, xs)
  | '-' :: xs ->
      (MINUS, xs)
  | '<' :: '=' :: xs ->
      (LTE, xs)
  | '<' :: xs ->
      (LT, xs)
  | '>' :: '=' :: xs ->
      (GTE, xs)
  | '>' :: xs ->
      (GT, xs)
  | '(' :: xs ->
      (LPAREN, xs)
  | ')' :: xs ->
      (RPAREN, xs)
  | c :: _ ->
      raise (LexError ("Unexpected character: " ^ String.make 1 c))
  | [] ->
      raise (LexError "Unexpected EOF")

let lex_token = function
  | [] ->
      raise (LexError "Unexpected EOF")
  | x :: _ as input when is_alpha x ->
      lex_ident input
  | x :: _ as input when is_num x ->
      lex_num input
  | xs ->
      lex_other xs

let rec lex = function
  | [] ->
      [EOF]
  | (' ' | '\t' | '\n' | '\r') :: xs ->
      lex xs
  | _ :: _ as input ->
      let token, rest = lex_token input in
      token :: lex rest
