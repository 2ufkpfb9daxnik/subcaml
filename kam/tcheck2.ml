type exp =
| IntLit of int
| BoolLit of bool
| Plus of exp * exp
| If of exp * exp * exp
| Eq of exp * exp
| Var of string

type ty = TInt | TBool


(* tcheck2 : exp -> ty *)
let rec tcheck2 e =
  match e with
  | IntLit (e) -> TInt
  | BoolLit (e) -> TBool
  | Plus (e1, e2) -> begin
    match (tcheck2 e1, tcheck2 e2) with
    | (TInt, TInt) -> TInt
    | _ -> failwith "type error in plus"
    end
  | If (e1, e2, e3) -> begin
    match (tcheck2 e1, tcheck2 e2, tcheck2 e3) with
    | (TBool, TInt, TInt) -> TInt
    | (TBool, TBool, TBool) -> TBool
    | _ -> failwith "type error in if"
    end
  | Eq (e1, e2) -> begin
    match (tcheck2 e1, tcheck2 e2) with
    | (TInt, TInt) -> TBool
    | (TBool, TBool) -> TBool
    | _ -> failwith "type error in eq"
  end
  (* | _ -> failwith "unknown expression" *)
