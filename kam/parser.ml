(* 字句解析 *)

(* 文字の種類を判定する *)

(* is_space : char -> bool *)
let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r'

(* is_digit : char -> bool *)
let is_digit c =
  '0' <= c && c <= '9'

(* is_alpha : char -> bool *)
let is_alpha c =
  ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c = '_'

(* is_alnum : char -> bool *)
let is_alnum c = is_alpha c || is_digit c

(* 連続する数字を整数にまとめる *)

(* 位置 pos から連続する数字を読み取り、
 * 読み取った整数値と次に読み取りをはじめる位置の組を返す
 * read_int : string -> int -> int -> int * int *)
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

(* 位置 pos から連続する英数字・アンダースコアを読み取り、
 * 読み取った単語と次に読み取りをはじめる位置の組を返す
 * read_word : string -> int -> int -> string * int *)
let read_word s len pos =
  (* 英数字・アンダースコアが途切れる位置を探す *)
  let rec find_end i =
    if i < len && is_alnum s.[i]
      then find_end (i + 1)
      else i
  in
  let next_pos = find_end pos in
  (* 切り出した部分文字列を単語として返す *)
  let word = String.sub s pos (next_pos - pos) in
  (word, next_pos)


(* トークンの型を定義する *)
type token =
  | INT of int    (* 整数リテラル: 12, 42 など *)
  | IDENT of string
  | PLUS          (* + *)
  | MINUS         (* - *)
  | TIMES         (* * *)
  | DIV           (* / *)
  | LPAREN        (* ( *)
  | RPAREN        (* ) *)
  | TRUE
  | FALSE
  | EQ
  | LT
  | GT
  | IF
  | THEN
  | ELSE
  | LET
  | IN
  | FUN
  | ARROW
  | LE
  | GE
  | NEQ
  | REC
  | EOF           (* 入力の終端 *)

(* string_of_token : token -> string *)
let string_of_token t =
  match t with
  | INT n   -> string_of_int n
  | IDENT x -> x
  | PLUS    -> "+"
  | MINUS   -> "-"
  | TIMES   -> "*"
  | DIV     -> "/"
  | LPAREN  -> "("
  | RPAREN  -> ")"
  | TRUE    -> "true"
  | FALSE   -> "false"
  | EQ      -> "="
  | LT      -> "<"
  | GT      -> ">"
  | IF      -> "if"
  | THEN    -> "then"
  | ELSE    -> "else"
  | LET     -> "let"
  | IN      -> "in"
  | FUN     -> "fun"
  | ARROW   -> "->"
  | LE      -> "<="
  | GE      -> ">="
  | NEQ     -> "<>"
  | REC     -> "rec"
  | EOF     -> "EOF"


(* 文字列全体を先頭から走査する *)

(* 常に1文字で独立する区切り文字をトークンに変換する *)
(* token_of_delim : char -> token option *)
let token_of_delim c =
  match c with
  | '(' -> Some LPAREN
  | ')' -> Some RPAREN
  | _ -> None

(* 演算子記号を構成する文字か判定する *)
(* is_symbol_char : char -> bool *)
let is_symbol_char c =
  match c with
  | '+' | '-' | '*' | '/' | '=' | '<' | '>' | '|' | '&'
  | '!' | '@' | '$' | '%' | '^' | '?' | ':' | '.' -> true
  | _ -> false

(* startの位置から記号文字が続く間だけ読み進め、文字列と次の位置を返す *)
(* read_symbol : string -> int -> int -> string * int *)
let read_symbol s len start =
  let rec loop pos =
    if pos < len && is_symbol_char s.[pos]
      then loop (pos + 1)
      else (String.sub s start (pos - start), pos)
  in 
  loop start 

(* 記号文字列を対応するトークンに変換する *)
(* token_of_sybmol : string -> token option *)
let token_of_symbol sym =
  match sym with
  | "+"  -> Some PLUS
  | "-"  -> Some MINUS
  | "*"  -> Some TIMES
  | "/"  -> Some DIV
  | "="  -> Some EQ
  | "<"  -> Some LT
  | ">"  -> Some GT
  | "->" -> Some ARROW
  | "<=" -> Some LE
  | ">=" -> Some GE
  | "<>" -> Some NEQ
  | _    -> None

(* 単語を対応するトークンに変換する *)
(* token_of_word : string -> token option *)
let token_of_word w = 
  match w with
  | "true"  -> TRUE
  | "false" -> FALSE
  | "if"    -> IF
  | "then"  -> THEN
  | "else"  -> ELSE
  | "let"   -> LET
  | "in"    -> IN
  | "fun"   -> FUN
  | "rec"   -> REC
  | _       -> IDENT w

(* 文字列全体を先頭から走査し、トークンのリストに変換する *)
(* lex : string -> (token list, string) result *)
let lex s =
  let len = String.length s in
  (* pos: 現在の読み取り位置、acc: 読み取ったトークンを逆順に貯めるリスト *)
  let rec loop pos acc =
    if len <= pos
      then Ok (List.rev (EOF :: acc)) (* 文字列の末尾に達したので、終端トークンEOFを加えて順序をもとに戻す *)
      else
        let c = s.[pos] in
        if is_space c
          then loop (pos + 1) acc (* 空白文字はトークンにせず、位置を1つ進めて次を読む*)
          else if is_digit c
            then (* 数字が続く限りまとめて整数トークンにし、数字の直後の位置から再開する *)
              let (n, next_pos) = read_int s len pos in
              loop next_pos (INT n :: acc)
            else if is_alpha c
              then
                (* 英数字・アンダースコアが続く限りまとめて単語にし、予約語または識別子トークンに変換する *)
                let (word, next_pos) = read_word s len pos in
                loop next_pos (token_of_word word :: acc)
              else if is_symbol_char c
                then (* 演算子記号が続く限りまとめて切り出し、トークンに変換する*)
                let (sym, next_pos) = read_symbol s len pos in
                (match token_of_symbol sym with
                 | Some tok -> loop next_pos (tok :: acc)
                 | None -> Error ("Lex error: unknown symbol " ^ sym))
                else (* 1文字の区切り文字をトークンに変換する *)
                  (match token_of_delim c with
                   | Some tok -> loop (pos + 1) (tok :: acc)
                   | None -> Error ("Lex error: unknown char" ^ String.make 1 c))
  in loop 0 []




(* 構文解析 *)

type exp =
  | IntLit of int
  | BoolLit of bool
  | Plus of exp * exp
  | Minus of exp * exp
  | Times of exp * exp
  | Div of exp * exp
  | Eq of exp * exp
  | Lt of exp * exp
  | Gt of exp * exp
  | If of exp * exp * exp
  | Var of string
  | Let of string * exp * exp
  | Fun of string * exp
  | Le of exp * exp
  | Ge of exp * exp
  | Neq of exp * exp
  | App of exp * exp
  | LetRec of string * string * exp * exp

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

(* パーサ p を実行し、失敗したらもとのトークン列のままパーサqを試す *)
(* ( <|> ): 'a parser -> 'a parser -> 'a parser *)
let ( <|> ) p q tokens =
  match p tokens with
  | Ok (v, rest) -> Ok (v, rest) (* 左側のパーサ p が成功したら、その結果をそのまま採用する *)
  | Error _ -> q tokens (* 左側が失敗したら、もとのトークン列をそのまま右側のパーサへ渡して試す *)


(*　1個のトークンを読み取る *)
(* 指定したトークン expected が先頭にあれば消費して () を返し、なければエラーを返す *)
(* expect : token -> unit parser *)
let expect expected tokens =
  match tokens with
  | tok :: rest ->
    if tok = expected
      then Ok ((), rest) (* 期待したトークンと一致したので、() の残りのトークン列を返す *)
      else Error ("Parse error: expected "
                    ^ string_of_token expected
                    ^ " but got "
                    ^ string_of_token tok)
  | [] -> Error ("Parse error: expected "
                    ^ string_of_token expected
                    ^ " but got empty input")

(* 先頭のトークンが整数 INT n であれば、その数値 n と残りのトークン列を返す *)
(* int_p : int parser *)
let int_p tokens =
  match tokens with
  | INT n :: rest -> Ok (n, rest) (* 整数トークンから数値nを取り出し、残りのトークン列とともに返す *)
  | tok :: _ -> Error ("Parse error: expected integer but got " (* 整数以外のトークンが来ているためエラーとを返す *)
                          ^ string_of_token tok) 
  | [] -> Error "Parse error: expected integer but got empty input" (* トークン列が空になっている場合 *)

(* 先頭のトークンが識別子 IDENT x であれば、その文字列 x と残りのトークン列を返す *)
(* ident_p : string parser *)
let ident_p tokens =
  match tokens with
  | IDENT x :: rest -> Ok (x, rest) (* 識別子トークンから変数名 x を取り出し、残りのトークン列とともに返す*)
  | tok :: _ -> Error ("Parse error: expected identifier but got " (* 識別子以外のトークンが来ているためエラーを返す *)
                          ^ string_of_token tok)
  | [] -> Error "Parse error: expected identifier but got empty input" (* トークン列が空になっている場合 *)

(* 先頭がIDENT である間だけ識別子を連続して読み取る *)
(* params_p : string list parser *)
let rec params_p tokens =
  match tokens with
  | IDENT x :: rest ->
    (let* xs = params_p in
     return (x :: xs))
      rest
  | _ -> return [] tokens

(* 仮引数リストと本体を右から Fun で入れ子にする *)
(* wrap_funs : string list -> exp -> exp *)
let rec wrap_funs params body =
  match params with
  | [] -> body
  | x :: xs -> Fun (x, wrap_funs xs body)

(* 整数トークンを読み取り、整数リテラルの抽象構文木 IntLit n を返す *)
(* int_expr : exp parser *)
let int_expr =
  let* n = int_p in
  return (IntLit n)

(* 真偽値トークンを読み取り、真偽値リテラルの抽象構文木 BoolLit を返す *)
(* bool_expr : exp parser *)
let bool_expr = 
  (let* _ = expect TRUE in
   return (BoolLit true))
 <|>
  (let* _  = expect FALSE in
   return (BoolLit false))

(* 整数、真偽値、変数、または括弧で囲まれた式を解析する *)
(* primary_expr : exp parser *)
let var_expr =
  let* x = ident_p in
  return (Var x)

(* 括弧で囲まれた式 ( e ) を解析する *)
(* paren_expr : exp parser *)
let rec paren_expr tokens =
  (let* _ = expect LPAREN in
   (* 開括弧の後ろにある式全体を解析する *)
   let* e = expr in
   (* 閉じ括弧を消費して、内側の構文木 e だけを返す*)
   let* _ = expect RPAREN in
   return e)
    tokens

(* 整数、真偽値、または括弧で囲まれた式を解析する *)
(* primary_expr : exp parser *)
and primary_expr tokens =
  (int_expr <|> bool_expr <|> var_expr <|> paren_expr) tokens

(* 関数適用を左結合で解析する *)
(* app_expr : exp parser *)
and app_expr tokens =
  let rec loop current tokens =
    match tokens with
    | INT _ :: _ | TRUE :: _ | FALSE :: _ | IDENT _ :: _ | LPAREN :: _ ->
      (let* arg = primary_expr in
       loop (App (current, arg)))
        tokens
    | _ -> return current tokens
  in
  (let* fn = primary_expr in
   loop fn)
    tokens

(* 単項マイナス (-e) または関数適用を解析する *)
(* unary_expr : exp parser *)
and unary_expr tokens =
  match tokens with
  | MINUS :: rest ->
    (let* e = unary_expr in
     return (Minus (IntLit 0, e)))
      rest
  | _ -> app_expr tokens
    
(* かけ算・割り算を左結合で解析する *)
(* times_div_expr : exp parser *)
and times_div_expr tokens =
  (* e1 はこれまでに左側から組み立てた構文木 *)
  let rec loop e1 tokens =
    (((let* _ = expect TIMES in
       (* * に続く右辺の項 e2 を読み取り、Times (e1, e2) を作って次へ進む *)
       let* e2 = unary_expr in
       loop (Times (e1, e2)))
      <|>
      (let* _ = expect DIV in
       (* / に続く右辺の項を読み取り、Div (e1, e2) を作って次へ進む *)
       let* e2 = unary_expr in
       loop (Div (e1, e2))))
     <|>
     (* 後ろに * も / も続いていなければ、これまでの構文木 e1 を確定して返す *)
     return e1)
      tokens
  in
  (* まず左端の1項を読み取り、それを初期値として後続の演算子を畳み込む *)
  (let* e1 = unary_expr in
   loop e1)
    tokens

(* 足し算・引き算を左結合で解析する *)
(* plus_minus_expr : exp parser *)
and plus_minus_expr tokens =
  let rec loop e1 tokens =
    (((let* _ = expect PLUS in
       let* e2 = times_div_expr in
       loop (Plus (e1, e2)))
      <|>
      (let* _ = expect MINUS in
       let* e2 = times_div_expr in
       loop (Minus (e1, e2))))
     <|>
    return e1)
     tokens
  in
  (let* e1 = times_div_expr in
   loop e1)
    tokens

(* 比較演算子 = を左結合で解析する *)
(* comp_expr : exp parser *)
and comp_expr tokens =
  let rec loop e1 tokens =
    ((let* _ = expect EQ in
      (* = に続く右辺の式 e2 を読み取り、Eq (e1, e2) を作って次へ進む *)
      let* e2 = plus_minus_expr in
      loop (Eq (e1, e2)))
     <|>
    ((let* _ = expect LT in
      let* e2 = plus_minus_expr in
      loop (Lt (e1, e2))))
     <|>
    ((let* _ = expect GT in
      let* e2 = plus_minus_expr in
      loop (Gt (e1, e2))))
     <|>
    ((let* _ = expect LE in
      let* e2 = plus_minus_expr in
      loop (Le (e1, e2))))
    <|>
    ((let* _ = expect GE in
      let* e2 = plus_minus_expr in
      loop (Ge (e1, e2))))
    <|>
     ((let* _ = expect NEQ in
       let* e2 = plus_minus_expr in
       loop (Neq (e1, e2))))
    <|>
     (* 後ろに = に続いていなければ、これまでの構文木 e1 を確定して返す *)
     return e1)
       tokens
  in
  (* まず左端の式を読み取り、それを初期値として後続の演算子を畳み込む *)
  (let* e1 = plus_minus_expr in
   loop e1)
    tokens

(* if 式 (if e1 then e2 else e3) または比較式を解析する *)
and if_expr tokens =
  match tokens with
  | IF :: rest ->
    (* 先頭の if を消費し、残りのトークン列から e1, then, e2, else, e3 を順に読む *)
    (let* e1 = expr in
     let* _ = expect THEN in
     let* e2 = expr in
     let* _ = expect ELSE in
     let* e3 = expr in
     return (If (e1, e2, e3)))
      rest
  | _ -> comp_expr tokens (* 先頭が IF でなければ比較式として解析する *)

(* let 式 (let x = e1 in e2) を解析する *)
(* let_expr : exp parser *)
and let_expr tokens =
  let after_name name rest =
    match rest with
    | IDENT _ :: _ ->
      (let* x = ident_p in
       let* _ = expect EQ in
       let* e1 = expr in
       let* _ = expect IN in
       let* e2 = expr in
       return (Let (name, Fun (x, e1), e2)))
        rest
    | _ ->
      (let* _ = expect EQ in
       let* e1 = expr in
       let* _ = expect IN in
       let* e2 = expr in
       return (Let (name, e1, e2)))
        rest
  in
  (let* _ = expect LET in
   let* name = ident_p in
   after_name name)
    tokens

(* 再帰関数定義 (let rec f x = e1 in e2) を解析する *)
(* let_rec_expr : exp parser *)
and let_rec_expr tokens =
  (let* _ = expect LET in
   let* _ = expect REC in
   let* f = ident_p in
   let* x = ident_p in
   let* _ = expect EQ in
   let* e1 = expr in
   let* _ = expect IN in
   let* e2 = expr in
   return (LetRec (f, x, e1, e2)))
    tokens

(* 無名関数を解析する *)
(* fun_expr : exp parser *)
and fun_expr tokens =
  match tokens with
  | FUN :: rest ->
    (let* x = ident_p in
     let* xs = params_p in
     let* _ = expect ARROW in
     let* body = expr in
     return (wrap_funs (x :: xs) body))
      rest
  | _ -> comp_expr tokens

(* 式全体 (let 式・if 式・比較式) を解析する *)
(* expr : exp parser *)
and expr tokens =
  match tokens with
  | LET :: REC :: _ -> let_rec_expr tokens
  | LET :: _ -> let_expr tokens
  | IF :: _ -> if_expr tokens
  | FUN :: _ -> fun_expr tokens
  | _ -> comp_expr tokens  

(* 文字列を構文解析し、抽象構文木を返す *)
(* parse : token list -> (exp, string) result *)
let parse tokens =
  (* 式全体を解析し、末尾の EOF まで過不足無く消費できたかを確認するパーサ *)
  let full_parser =
    let* e = expr in
    let* _ = expect EOF in
    return e
  in
  match full_parser tokens with
  | Ok (e, _) -> Ok e (* 全てのトークンを正しく消費できたので構文木 e を返す *)
  | Error msg -> Error msg (* 構文エラーまたは末尾に余分なトークンが残っている場合 *)

(* 文字列を字句解析してから構文解析し、抽象構文木を返す *)
(* parse_string : string -> (exp, string) result *)
let parse_string s =
  match lex s with
  | Error msg -> Error msg (* 字句解析で不正な文字が見つかった場合はそのエラーをそのまま返す *)
  | Ok tokens -> parse tokens
