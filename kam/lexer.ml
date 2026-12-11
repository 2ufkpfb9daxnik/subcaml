(* 字句解析でよく使う関数 *)

(* is_sapce : char -> bool *)
let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r'

(* is_digit : char -> bool *)
let is_digit c =
  '0' <= c && c <= '9'

(* 位置 pos から連続する数字を読み取り、
 * 読み取った整数値と次に読み取りをはじめる位置の組を返す
 * read_int : string -> int -> int * int *)
let read_int s len pos =
  (* 数字が途切れる位置を探す *)
  let rec find_end i =
    if i < len && is_digit s.[i]
      then find_end (i + 1)
      else i
  in
  let next_pos = find_end pos in
  (* 切り出した部分文字列を整数に変換する *)
  let num_str = String.sub s pos (next_pos - pos) in
  (int_of_string num_str, next_pos)

type token =
  | INT of int    (* 整数リテラル: 12, 42 など *)
  | PLUS          (* + *)
  | MINUS         (* - *)
  | TIMES         (* * *)
  | DIV           (* / *)
  | LPAREN        (* ( *)
  | RPAREN        (* ) *)
  | EOF           (* 入力の終端 *)

(* string_of_token : token -> string *)
let string_of_token t =
  match t with
  | INT n -> string_of_int n
  | PLUS -> "+"
  | MINUS -> "-"
  | TIMES -> "*"
  | DIV -> "/"
  | LPAREN -> "("
  | RPAREN -> ")"
  | EOF -> "EOF"