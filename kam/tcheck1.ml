type exp =
| IntLit of int
| BoolLit of bool
| Plus of exp * exp
| If of exp * exp * exp
| Eq of exp * exp

type ty = TInt | TBool


(* tcheck1 : exp -> ty *)
let rec tcheck1 e =
  match e with
  | IntLit (e) -> TInt
  | BoolLit (e) -> TBool
  | Plus (e1, e2) -> begin
    match (tcheck1 e1, tcheck1 e2) with
    | (TInt, TInt) -> TInt
    | _ -> failwith "type error in plus"
    end
  | If (e1, e2, e3) -> begin
    match (tcheck1 e1, tcheck1 e2, tcheck1 e3) with
    | (TBool, TInt, TInt) -> TInt
    | (TBool, TBool, TBool) -> TBool
    | _ -> failwith "type error in if"
    end
  | Eq (e1, e2) -> begin
    match (tcheck1 e1, tcheck1 e2) with
    | (TInt, TInt) -> TBool
    | (TBool, TBool) -> TBool
    | _ -> failwith "type error in eq"
  end
  (* | _ -> failwith "unknown expression" *)
