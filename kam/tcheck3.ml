(* type exp =
| IntLit of int
| BoolLit of bool
| Plus of exp * exp
| If of exp * exp * exp
| Eq of exp * exp
| Var of string
| Fun of string * exp
| App of exp * exp *)

type ty = TInt | TBool | TArrow of ty * ty
type tyenv = (string * ty) list

let rec lookup x env =
  match env with
  | [] -> failwith ("unbound variable:" ^ x)
  | (y, v)::tl -> if x = y 
                  then v
                  else lookup x tl

(* tcheck3 : (string * ty) list -> exp -> ty *)
let rec tcheck3 te e =
  match e with
  | Var (s) -> lookup s te 
  | IntLit (_) -> TInt
  | BoolLit (_) -> TBool
  | Plus (e1, e2) -> begin
    match (tcheck3 te e1, tcheck3 te e2) with
    | (TInt, TInt) -> TInt
    | _ -> failwith "type error in plus" end
  | If (e1, e2, e3) -> begin
    match (tcheck3 te e1, tcheck3 te e2, tcheck3 te e3) with
    | (TBool, TInt, TInt) -> TInt
    | (TBool, TBool, TBool) -> TBool
    | _ -> failwith "type error in if" end
  | Eq (e1, e2) -> begin
    match (tcheck3 te e1, tcheck3 te e2) with
    | (TInt, TInt) -> TBool
    | (TBool, TBool) -> TBool
    | _ -> failwith "type error in eq" end
  | Fun (x, e1) ->
    let t1 = lookup x te in
    let t2 = tcheck3 te e1 in
    TArrow (t1, t2)
  | App (e1, e2) ->
    let t1 = tcheck3 te e1 in
    let t2 = tcheck3 te e2 in
    begin match t1 with
    | TArrow (t10, t11) -> 
      if t2 = t10 
        then t11
        else failwith "type error in App"
    | _ -> failwith "type error in app" end
| _ -> failwith "unknown expression"