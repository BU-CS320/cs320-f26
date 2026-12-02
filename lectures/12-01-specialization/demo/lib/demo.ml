include Utils

let ( let* ) = Result.bind

let parse (s : string) : prog option =
  match Parser.prog Lexer.read (Lexing.from_string s) with
  | e -> Some e
  | exception _ -> None

module M = Map.Make (String)
type ctxt = ty_scheme M.t

(* τ₁  ≐ τ₂ *)
type constr = ty * ty

let fresh =
  let counter = ref 0 in
  fun () ->
  counter := !counter + 1;
  TPar ("\'" ^ string_of_int !counter)

let ty_subst t' x t =
  let rec go = function
    | TInt -> TInt
    | TBool -> TBool
    | TFun (t1, t2) -> TFun (go t1, go t2)
    | TPar a -> if x = a then t' else TPar a
  in go t

let instantiate (xs, t) =
  List.fold_left
    (fun ty x -> ty_subst (fresh ()) x ty)
    t
    xs

let rec nub = function
  | [] -> []
  | x :: xs -> x :: nub (List.filter ((<>) x) xs)

let fv t =
  let rec go = function
  | TInt | TBool -> []
  | TFun (t1, t2) -> go t1 @ go t2
  | TPar a -> [a]
  in nub (go t)

module Unifier = struct
  type t = (string * ty) list

  let apply (sol : t) (ty : ty) : ty =
    List.fold_right
      (fun (x, t) acc -> ty_subst t x acc)
      sol
      ty

  let principal (sol : t) (ty : ty) : (ty_scheme, string) result =
    let ty = apply sol ty in
    Ok (fv ty, ty)

  let rec unify (t1 : ty) (t2 : ty) (sol : t) : (t, string) result =
    let t1 = apply sol t1 in
    let t2 = apply sol t2 in
    match t1, t2 with
    | _ when t1 = t2 -> Ok sol
    | TFun (s1, t1), TFun (s2, t2) ->
       let* sol = unify s1 s2 sol in
       let* sol = unify t1 t2 sol in
       Ok sol
    | TPar a, t | t, TPar a ->
       if List.mem a (fv t)
       then Error "circular type"
       else Ok ((a, t) :: sol)
      | _ -> Error "type mismatch"
end

(* Γ ⊢ e : τ ⊣ 𝒞 *)
let rec type_of (ctxt : ctxt) (e : expr) (sol : Unifier.t) : (ty * Unifier.t, string) result =
  match e with
  | Num _ -> Ok (TInt, sol)
  | Bool _ -> Ok (TBool, sol)
  | Add (e1, e2) ->
     let* t1, sol = type_of ctxt e1 sol in
     let* sol = Unifier.unify TInt t1 sol in
     let* t2, sol = type_of ctxt e2 sol in
     let* sol = Unifier.unify TInt t2 sol in
     Ok (TInt, sol)
  | Eq (e1, e2) ->
     let* t1, sol = type_of ctxt e1 sol in
     let* sol = Unifier.unify TInt t1 sol in
     let* t2, sol = type_of ctxt e2 sol in
     let* sol = Unifier.unify TInt t2 sol in
     Ok (TBool, sol)
  | If (e1, e2, e3) ->
     let* t1, sol = type_of ctxt e1 sol in
     let* sol = Unifier.unify TBool t1 sol in
     let* t2, sol = type_of ctxt e2 sol in
     let* t3, sol = type_of ctxt e3 sol in
     let* sol = Unifier.unify t2 t3 sol in
     Ok (t3, sol)
  | Let (x, e1, e2) ->
     let* t1, sol = type_of ctxt e1 sol in
     type_of (M.add x ([], t1) ctxt) e2 sol
  | Fun (x, e) ->
     let a = fresh () in
     let* t, sol = type_of (M.add x ([], a) ctxt) e sol in
     Ok (TFun (a, t), sol)
  | App (e1, e2) ->
     let* t1, sol = type_of ctxt e1 sol in
     let* t2, sol = type_of ctxt e2 sol in
     let a = fresh () in
     let* sol = Unifier.unify (TFun (t2, a)) t1 sol in
     Ok (a, sol)
  | Var x ->
     match M.find_opt x ctxt with
     | Some ty_s -> Ok (instantiate ty_s, [])
     | None -> Error "unknown variable"

let rec type_of_prog ctxt p =
  match p with
  | [] -> Ok ctxt
  | (x, e) :: p ->
     let* ty, sol = type_of ctxt e [] in
     let* p_ty = Unifier.principal sol ty in
     type_of_prog (M.add x p_ty ctxt) p

let rec eval (env : env) (e : expr) : value =
  let rec go e =
    match e with
    | Var x -> Env.find x env
    | Num n -> VNum n
    | Bool b -> VBool b
    | Let(x, e1, e2) -> eval (Env.add x (go e1) env) e2
    | App (e1, e2) -> (
      match go e1 with
      | VClos (x, e, env') -> eval (Env.add x (go e2) env') e
      | _ -> assert false
    )
    | Fun (x, e) -> VClos (x, e, env)
    | Add (e1, e2) -> (
      match go e1 , go e2 with
      | VNum n1, VNum n2 -> VNum (n1 + n2)
      | _ -> assert false
    )
    | Eq (e1, e2) -> (
      match go e1 , go e2 with
      | VNum n1, VNum n2 -> VNum (n1 + n2)
      | _ -> assert false
    )
    | If (e1, e2, e3) -> (
      match go e1 with
      | VBool b -> if b then go e2 else go e3
      | _ -> assert false
    )
  in go e

let rec eval_prog env prog =
  match prog with
  | [] -> env
  | (name, binding) :: p ->
     eval_prog (Env.add name (eval env binding) env) p

let interp (s : string) =
  match parse s with
  | None -> failwith "Parse error"
  | Some p ->
     match type_of_prog Env.empty p with
     | Error err -> failwith ("Type error: "^ err)
     | Ok ctxt ->
        ctxt |> Env.to_list, eval_prog Env.empty p |> Env.to_list
