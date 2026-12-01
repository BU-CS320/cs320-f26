include Utils

let parse (s : string) : prog option =
  match Parser.prog Lexer.read (Lexing.from_string s) with
  | e -> Some e
  | exception _ -> None

module M = Map.Make (String)
type ctxt = ty_scheme M.t

(* τ₁  ≐ τ₂ *)
type constr = ty * ty

(* A LITTLE ASIDE ON BIND and let* *)

let bind
      (ra : ('a, 'e) result)
      (f : 'a -> ('b, 'e) result)
    : ('b, 'e) result =
  match ra with
  | Ok a -> f a (* keep going *)
  | Error e -> Error e (* propagate error *)

let ( let* ) = bind

(*
  let* x = some_result in
  let* y = some_other_result in
  g x y

  bind some_result (fun x ->
  bind some_other_result (fun y ->
  g x y))

  match some_result with
  | Ok a -> (fun x -> ...) a
  | Error e -> Error e

  match some_result with
  | Ok x -> ...
  | Error e -> Error e

  match some_result with
  | Ok x -> let* y = some_other_result in g x y
  | Error e -> Error e

  match some_result with
  | Ok x -> (
    match some_other_result with
    | Ok y -> g x y
    | Error e -> Error e
  )
  | Error e -> Error e
 *)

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

(* Γ ⊢ e : τ ⊣ 𝒞 *)
let rec type_of (ctxt : ctxt) (e : expr) : (ty * constr list, string) result =
  match e with
  | Num _ -> Ok (TInt, [])
  | Bool _ -> Ok (TBool, [])
  | Add (e1, e2) ->
     let* t1, cs1 = type_of ctxt e1 in
     let* t2, cs2 = type_of ctxt e2 in
     Ok (TInt, [(t1, TInt); (t2, TInt)] @ cs1 @ cs2)
  | Eq (e1, e2) ->
     let* t1, cs1 = type_of ctxt e1 in
     let* t2, cs2 = type_of ctxt e2 in
     Ok (TBool, [(t1, TInt); (t2, TInt)] @ cs1 @ cs2)
  | If (e1, e2, e3) ->
     let* t1, cs1 = type_of ctxt e1 in
     let* t2, cs2 = type_of ctxt e2 in
     let* t3, cs3 = type_of ctxt e3 in
     Ok (t3, [(t1, TBool); (t2, t3)] @ cs1 @ cs2 @ cs3)
  | Let (x, e1, e2) ->
     let* t1, cs1 = type_of ctxt e1 in
     let* t2, cs2 = type_of (M.add x ([], t1) ctxt) e2 in
     Ok (t2, cs1 @ cs2)
  | Fun (x, e) ->
     let a = fresh () in
     let* t, cs = type_of (M.add x ([], a) ctxt) e in
     Ok (TFun (a, t), cs)
  | App (e1, e2) ->
     let* t1, cs1 = type_of ctxt e1 in
     let* t2, cs2 = type_of ctxt e2 in
     let a = fresh () in
     Ok (a, (t1, TFun (t2, a)) :: cs1 @ cs2)
  | Var x ->
     match M.find_opt x ctxt with
     | Some ty_s -> Ok (instantiate ty_s, [])
     | None -> Error "unknown variable"

type sol = (string * ty) list

let rec nub = function
  | [] -> []
  | x :: xs -> x :: nub (List.filter ((<>) x) xs)

let fv t =
  let rec go = function
  | TInt | TBool -> []
  | TFun (t1, t2) -> go t1 @ go t2
  | TPar a -> [a]
  in nub (go t)

let unify (cs : constr list) : (sol, string) result =
  let rec go acc cs =
    match cs with
    | [] -> Ok acc
    | (t1, t2) :: cs when t1 = t2 -> go acc cs
    | (TFun (s1, t1), TFun (s2, t2)) :: cs ->
       go acc ((s1, s2) :: (t1, t2) :: cs)
    | (TPar a, t) :: cs | (t, TPar a) :: cs ->
       if List.mem a (fv t)
       then Error "circular type"
       else
         go
           ((a, t) :: acc)     (* adding a ↦ t to solution *)
           (List.map           (* subbing t for a in remaining eqs *)
              (fun (t1, t2) ->
                ty_subst t a t1, ty_subst t a t2)
              cs)
    | _ -> Error "type mismatch"
  in
  go [] cs

let apply (sol : sol) (ty : ty) : ty =
  List.fold_right
    (fun (x, t) acc -> ty_subst t x acc)
    sol
    ty

let principal (cs : constr list) (ty : ty) : (ty_scheme, string) result =
  let* sol = unify cs in
  let ty = apply sol ty in
  Ok (fv ty, ty)

let rec type_of_prog ctxt p =
  match p with
  | [] -> Ok ctxt
  | (x, e) :: p ->
     let* ty, cs = type_of ctxt e in
     let* p_ty = principal cs ty in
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
