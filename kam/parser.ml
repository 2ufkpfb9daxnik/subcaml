(* 字句解析 *)

(* 文字の種類を判定する *)

(* is_sapce : char -> bool *)
let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r'

(* is_digit : char -> bool *)
let is_digit c =
  '0' <= c && c <= '9'


(* 連続する数字を整数にまとめる *)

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


(* トークンの型を定義する *)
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


(* 文字列全体を先頭から走査する *)

(* 1文字の記号を対応するトークンに変換する *)
(* token_of_char : char -> token option *)
let token_of_char c =
  match c with
  | '+' -> Some PLUS
  | '-' -> Some MINUS
  | '*' -> Some TIMES
  | '/' -> Some DIV
  | '(' -> Some LPAREN
  | ')' -> Some RPAREN
  | _   -> None

(* 文字列全体を先頭から走査し、トークンのリストに変換する *)
(* lex : string -> (token list, string) result *)
let lex s =
  let len = String.length s in
  (* pos: 現在の読み取り位置、acc: 読み取ったトークンを逆順に貯めるリスト *)
  let rec loop pos acc =
    if pos >= len
      then Ok (List.rev (EOF :: acc)) (* 文字列の末尾に達したので、終端トークンEOFを加えて順序をもとに戻す *)
      else
        let c = s.[pos] in
        if is_space c
          then loop (pos + 1) acc (* 空白文字はトークンにせず、位置を1つ進めて次を読む*)
          else if is_digit c
            then
              (* 数字が続く限りまとめて整数トークンにし、数字の直後の位置から再開する *)
              let (n, next_pos) = read_int s len pos in
              loop next_pos (INT n :: acc)
            else
              (* 1文字の記号かどうかを調べる *)
              match token_of_char c with
              | Some tok -> loop (pos + 1) (tok :: acc) (* 対応する記号トークンを先頭に追加し、位置を1つ進める *)
              | None -> (* 空白、数字、既知の記号いずれでもない不正な文字 *)
                  Error ("Lex error: unexpected character '"
                            ^ String.make 1 c
                            ^ "' at position "
                            ^ string_of_int pos)
  in loop 0 []

(* 構文解析 *)

type exp =
  | IntLit of int
  | Plus of exp * exp
  | Minus of exp * exp
  | Times of exp * exp
  | Div of exp * exp

(* トークン列を受け取り、(解析結果 * 残りのトークン列)か、エラーメッセージを返す型 *)
type 'a parser = token list -> ('a * token list, string) result

(* トークンを消費せず、値 v をそのまま成功結果として返すパーサ *)
(* return : 'a -> 'a parser *)
let return v tokens = Ok (v, tokens)

(* トークンを消費せず、エラーメッセージ msg を返して失敗するパーサ *)
(* fail : string -> 'a parser *)
let fail msg _tokens = Error msg

(* パーサ p を実行し、成功したらその結果を関数 f に渡して次のパーサを実行する *)
(* (let* ) : 'a parser -> ('a -> 'b parser) -> 'b parser *)
let ( let* ) p f tokens =
  match p tokens with
  | Ok (v, rest) -> f v rest (* 成功したら、取り出した値 v を f に渡し、残りのリスト rest で続行する *)
  | Error msg -> Error msg (* 失敗したら、それ以降の処理は行わずエラーメッセージをそのまま返す *)
