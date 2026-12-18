open Mlsem_common
open Mlsem_types
open Ast
module SA = Mlsem_system.Ast

(* Pattern Matching *)

let constr_of_patconstr = function
  | PCTuple n -> SA.Tuple n
  | PCCons -> SA.Cons
  | PCRec (fields, opened) -> SA.Rec (fields, opened)
  | PCTag t -> SA.Tag t
  | PCEnum e -> SA.Enum e
  | PCCustom (c, _) -> SA.CCustom c

let proj_of_patconstr c i =
  match c,i with
  | PCTuple n, i when i < n -> SA.Pi (n,i)
  | PCCons, 0 -> SA.Hd
  | PCCons, 1 -> SA.Tl
  | PCRec (fields, _), i -> SA.PiField (List.nth fields i)
  | PCTag t, 0 -> SA.PiTag t
  | PCCustom (_, ps), i -> SA.PCustom (List.nth ps i)
  | _, _ -> invalid_arg "Wrong constructor arity."

let type_of_patconstr c args =
  let constr = constr_of_patconstr c in
  Mlsem_system.Ast.construct constr args

let rec type_of_pat pat =
  match pat with
  | PType t -> t
  | PVar _ -> Ty.any
  | PConstructor (c, args) ->
    let args = List.map type_of_pat args in
    type_of_patconstr c args
  | PAnd (p1, p2) -> Ty.cap (type_of_pat p1) (type_of_pat p2)
  | POr (p1, p2) -> Ty.cup (type_of_pat p1) (type_of_pat p2)
  | PAssign _ -> Ty.any

(* Only meaningful on well-formed patterns (cf. {!check_pattern}), for which the
   two sides of a [POr] bind the same variables and the components of a
   conjunctive position bind disjoint ones. *)
let rec vars_of_pat pat =
  match pat with
  | PType _ -> VarSet.empty
  | PVar (_,x) | PAssign (_,x,_) -> VarSet.singleton x
  | PConstructor (_, args) ->
    List.fold_left VarSet.union VarSet.empty (List.map vars_of_pat args)
  | POr (p1, p2) -> VarSet.inter (vars_of_pat p1) (vars_of_pat p2)
  | PAnd (p1, p2) -> VarSet.union (vars_of_pat p1) (vars_of_pat p2)

let check_pattern pat =
  let error msg = invalid_arg ("Ill-formed pattern: "^msg^".") in
  let disjoint_union vss =
    List.fold_left (fun acc vs ->
      if VarSet.disjoint acc vs |> not then
        error "a variable is bound in several components of a conjunctive pattern" ;
      VarSet.union acc vs) VarSet.empty vss
  in
  let rec aux pat =
    match pat with
    | PType _ -> VarSet.empty
    | PVar (_,x) | PAssign (_,x,_) -> VarSet.singleton x
    | PConstructor (_, args) -> List.map aux args |> disjoint_union
    | PAnd (p1, p2) -> disjoint_union [aux p1 ; aux p2]
    | POr (p1, p2) ->
      let vs1, vs2 = aux p1, aux p2 in
      if VarSet.equal vs1 vs2 |> not then
        error "a variable is bound in only one side of a disjunctive pattern" ;
      vs1
  in
  aux pat |> ignore

let rec def_of_var_pat pat v e =
  match pat with
  | PVar (tys,v') when Variable.equal v v' -> tys,e
  | PAssign (tys,v', ty) when Variable.equal v v' -> tys,(Eid.unique (), Value ty)
  | PVar _ | PAssign _ | PType _ -> assert false
  | PAnd (p1, p2) ->
    (* [v] is bound in exactly one of the two sides, cf. {!check_pattern} *)
    if vars_of_pat p1 |> VarSet.mem v
    then def_of_var_pat p1 v e
    else def_of_var_pat p2 v e
  | POr (p1, p2) ->
    let tys1, e1 = def_of_var_pat p1 v (refresh e) in
    let tys2, e2 = def_of_var_pat p2 v (refresh e) in
    let case = Ite (e, type_of_pat p1, e1, e2) in
    tys1@tys2, (Eid.unique (), case)
  | PConstructor (c, ps) ->
    let i = List.find_index (fun p -> vars_of_pat p |> VarSet.mem v) ps |> Option.get in
    def_of_var_pat (List.nth ps i) v
      (Eid.derive (fst e), Projection (proj_of_patconstr c i, e))

(* Encodes a pattern matching as a [let] binding the scrutinee, followed by a
   chain of typecases testing the successive patterns.

   The [let] is partitioned along the patterns' types, refined so that cell [i]
   excludes the patterns before it — matching is first-match-wins, so branch [i]
   only sees the values the earlier branches did not take. The last cell is what
   no pattern matches.

   The chain ends with a default branch that must never be reachable: it casts
   [x] to [empty], which succeeds exactly when the type system can prove no
   value reaches it — that is how non-exhaustive matches are rejected. It goes
   through [Normalize] so that the emptiness test uses the configured
   normalization, and its notices are disabled so the branch, which the user did
   not write, is never reported as unreachable code. *)
let encode_pattern_matching id e pats =
  pats |> List.iter (fun (pat,_) -> check_pattern pat) ;
  let x = MVariable.create Immut None in
  let ts = pats |> List.map fst |> List.map type_of_pat in
  let dom, ts = List.fold_left (fun (dom,res) ty -> (Ty.diff dom ty, (Ty.cap dom ty)::res)) (Ty.any,[]) ts in
  let ts = List.rev (if Ty.is_empty dom then ts else dom::ts) in
  let body_of_pat pat e =
    let add_def acc v =
      (* The projections extracting [v] out of [x] are generated code, but a
         failure in them is best reported on [v] itself. *)
      let eid = Eid.generated_with_pos (Variable.get_location v) in
      let tys,d = def_of_var_pat pat v (eid, Var x) in
      (Eid.refresh (fst acc), Let (tys, v, d, acc))
    in
    List.fold_left add_def e (vars_of_pat pat |> VarSet.elements)
  in
  let add_branch acc (t, e) =
    Eid.unique (), Ite ((Eid.unique (), Var x), t, e, acc)
  in
  let pats = pats |> List.map (fun (pat, e) ->
    (type_of_pat pat, body_of_pat pat e)) |> List.rev in
  let default_eid = Eid.generated_with_pos (fst e |> Eid.loc) in
  let default = Eid.unique (), Constructor (SA.Normalize, [Eid.unique (), Var x]) in
  let default = default_eid, TypeCast (default, GTy.empty, CheckStatic) in
  let body = List.fold_left add_branch default pats in
  (* The chain of typecases is the matching of [x]: it represents the pattern
     matching (whose scrutinee is bound by the [let]), even when the [let] gets
     floated out of its context (cf. [try_elim_ret], [Optimize]). *)
  let body = if List.is_empty pats then body else Eid.refresh id, snd body in
  Let (ts, x, e, body)

let eliminate_pattern_matching e =
  let aux (id,e) =
    let e = match e with
    | PatMatch (e, pats) -> encode_pattern_matching id e pats
    | e -> e
    in (id, e)
  in
  map aux e

(* Imperative constructs *)

let eliminate_if_while_break_return e =
  let aux (id,e) =
    match e with
    | Lambda (tys, ty, v, e) ->
      let block = Eid.unique (), Block (BFun, e) in
      id, Lambda (tys, ty, v, block)
    (* The id of an [If] (resp. [While]) is kept by the node that denotes the
       statement, the [Ignore] (resp. the [Loop]): the [Ite] inside denotes the
       value of a branch (resp. of an iteration). *)
    | If (e,t,e1,e2) ->
      let e2 = match e2 with None -> Eid.unique (), Void | Some e2 -> e2 in
      let body = Eid.derive id, Ite (e, t, e1, e2) in
      id, Ignore body
    | While (e,t,e1) ->
      let body = Eid.derive id, Ite (e, t, e1, (Eid.unique (), Void)) in
      let block = Eid.unique (), Block (BLoop, body) in
      id, Loop block
    | Break -> id, Ret (BLoop, None)
    | Return e -> id, Ret (BFun, Some e)
    | e -> id, e
  in
  map aux e

(* Eliminate blocks *)

let has_eliminable_ret bid e =
  try
    let f = function
    | (_, Lambda _) | (_, LambdaRec _) | (_, Isolate _) | (_, Loop _) | (_, Alt _)
    | (_, App _) | (_, Constructor _) | (_, GConstructor _) | (_, Operation _) | (_, Projection _)
    | (_, VarAssign _) -> false
    | (_, Block _) -> assert false
    | (_, Ret (bid', _)) when bid=bid' -> raise Exit
    | _ -> true
    in
    iter' f e ; false
  with Exit -> true

(* Eliminates the [Ret]s of block [bid] by pushing the *continuation* — the code
   that would run after the current sub-expression — inwards, until it reaches
   the leaves. A [Ret] then simply discards the continuation it was handed,
   which is exactly its semantics.

   The continuation is represented as an expression containing [Hole 0], filled
   with whatever should run before it. The cases split in three groups:
   - base cases, where the continuation is simply appended;
   - "do-not-traverse" cases (lambdas, loops, applications, ...), whose
     sub-expressions cannot exit the block, so the continuation stays outside
     and only [~keep_ret:true] recursion happens inside;
   - "do-traverse" cases, where the continuation is pushed into the
     sub-expressions. When a construct has several such sub-expressions the
     continuation is *duplicated*, and each copy must get fresh expression ids
     (cf. [refresh]); the duplication is skipped when no branch actually
     contains an eliminable [Ret].

   [~keep_ret:false] eliminates the [Ret]s of [bid]; [~keep_ret:true] leaves
   them in place, for the sub-expressions this scheme cannot reach, where
   [elim_ret_args] takes over. *)
let rec try_elim_ret ~keep_ret bid e =
  let hole = Eid.dummy, Hole 0 in
  let fill e elt = fill_hole 0 elt e in
  let aux' e = try_elim_ret ~keep_ret:true bid e in
  let aux_noret' e = try_elim_ret ~keep_ret:false bid e in
  let rec aux (id,e) cont =
    let refresh_cont cont = refresh cont in
    let cont' e = fill cont e in
    (* A node that receives the continuation in its tail now denotes the
       continuation's value rather than its own: unless the continuation is
       empty, it must not keep its id (cf. [Eid.derive]). *)
    let tail_id id = match cont with _, Hole _ -> id | _ -> Eid.derive id in
    match e with
    (* Base cases *)
    | Hole _ | Void | Value _ | Var _ | Exc | Lambda _ | LambdaRec _ -> cont' (id,e)
    (* Do-not-traverse cases *)
    | Isolate e -> (id, Isolate (aux' e)) |> cont'
    | Constructor (c,es) -> (id, Constructor (c, List.map aux' es)) |> cont'
    | GConstructor (c,es) -> (id, GConstructor (c, List.map aux' es)) |> cont'
    | Alt (settings, es) -> (id, Alt (settings, List.map aux' es)) |> cont'
    | App (e1, e2) -> (id, App (aux' e1, aux' e2)) |> cont'
    | Operation (o,e) -> (id, Operation (o, aux' e)) |> cont'
    | Projection (p,e) -> (id, Projection (p, aux' e)) |> cont'
    | VarAssign (v,e) -> (id, VarAssign (v, aux' e)) |> cont'
    | Loop e -> (id, Loop (aux' e)) |> cont'
    (* Do-traverse cases *)
    | Voidify e ->
      (* Sound even when e is empty, because the continuation
         is always called at least once for non-ret expr *)
      (id, Voidify hole) |> cont' |> aux e
    | Ignore e -> (id, Ignore hole) |> cont' |> aux e
    | Declare (tys, v, e) -> (tail_id id, Declare (tys, v, aux e cont))
    | Let (tys, v, e1, e2) ->
      (tail_id id, Let (tys, v, hole, aux e2 cont)) |> aux e1
    | TypeCast (e, tau, c) ->
      (id, TypeCast (hole, tau, c)) |> cont' |> aux e
    | TypeCoerce (e, ty, c) ->
      (id, TypeCoerce (hole, ty, c)) |> cont' |> aux e
    | Try es when List.for_all (fun e -> not (has_eliminable_ret bid e)) es ->
      (* Do not duplicate the continuation if unnecessary *)
      (id, Try (List.map aux' es)) |> cont'
    | Try es ->
      let conts = List.map (fun _ -> refresh_cont cont) es in 
      (tail_id id, Try (List.map2 aux es conts))
    | Ite (e, tau, e1, e2) when not (has_eliminable_ret bid e1) && not (has_eliminable_ret bid e2) ->
      (* Do not duplicate the continuation if unnecessary *)
      (id, Ite (hole, tau, aux' e1, aux' e2)) |> cont' |> aux e
    | Ite (e, tau, e1, e2) ->
      let cont1, cont2 = refresh_cont cont, refresh_cont cont in
      (tail_id id, Ite (hole, tau, aux e1 cont1, aux e2 cont2)) |> aux e
    | Seq (e1,e2) -> (tail_id id, Seq (hole, aux e2 cont)) |> aux e1
    | Ret (bid', e) when bid'=bid && keep_ret ->
      id, Ret (bid', Option.map aux_noret' e)
    | Ret (bid', None) when bid'=bid -> id, Exc
    | Ret (bid', Some e) when bid'=bid -> aux_noret' e
    | Ret (bid', None) -> (id, Ret (bid', None)) |> cont'
    | Ret (bid', Some e) -> (id, Ret (bid', Some hole)) |> cont' |> aux e
    | PatMatch _ | If _ | While _  | Break | Return _ -> assert false
    | Block _ -> assert false
  in
  aux e hole

(* Fallback for the [Ret]s of [bid] that [try_elim_ret] left in place: each of
   them writes its argument to a mutable variable and then diverges, and the
   block reads that variable back at the end. Less precise than pushing the
   continuation, but it reaches arbitrarily deep inside a lambda or a loop.
   The variable is allocated on demand: creating one registers it globally
   (cf. [MVariable.create]), so we must not do it when no [Ret] needs it. *)
let elim_ret_args bid (id,e) =
  let v = lazy (MVariable.create MVariable.Mut None) in
  let rec treat_rets e =
    let f = function
    | (id,Lambda (tys, ty, v, e)) -> Some (id, Lambda (tys, ty, v, e))
    | (id,LambdaRec lst) -> Some (id, LambdaRec lst)
    | (_, Block _) -> assert false
    | (id, Ret (bid', Some e)) when bid'=bid ->
      let e = treat_rets e in
      let v = Lazy.force v in
      Some (id, Seq ((Eid.derive id, VarAssign (v, e)), (Eid.unique (), Exc)))
    | (id, Ret (bid', None)) when bid'=bid -> Some (id, Exc)
    | _ -> None
    in
    map' f e
  in
  let e = treat_rets (id,e) in
  if Lazy.is_val v
  then
    let v = Lazy.force v in
    (* These nodes denote the result of the block (returns included), not
       the body [(id,e)], which keeps its id *)
    let body = Eid.derive id, VarAssign (v, e) in
    let body = Eid.derive id, Seq ((Eid.unique (), Voidify body), (Eid.unique (), Var v)) in
    Eid.derive id, Declare ([], v, body)
  else e

let clean_unreachable e =
  let rec ends_with_exc e =
    match snd e with
    | Exc -> true
    | Seq (_, e2) -> ends_with_exc e2
    | _ -> false
  in
  let f = function
  | (_, Block _) -> assert false
  | (_, Seq (e, _)) when ends_with_exc e -> e
  | e -> e
  in
  map f e

let eliminate_blocks e =
  let aux (id,e) =
    match e with
    | Block (bid, e) ->
      try_elim_ret ~keep_ret:false bid e |> elim_ret_args bid
    | e -> id, e
  in
  map aux e |> clean_unreachable

(* Main *)

let eliminate_cf t =
  let rec aux (id, e) =
    let e = match e with
    | Hole n -> MAst.Hole n
    | Void -> MAst.Void
    | Voidify e -> MAst.Voidify (aux e)
    | Ignore e -> MAst.Ignore (aux e)
    | Isolate e -> aux e |> snd
    | Value t -> MAst.Value t
    | Var v -> MAst.Var v
    | Constructor (c, es) -> MAst.Constructor (c, List.map aux es)
    | GConstructor (c, es) -> MAst.GConstructor (c, List.map aux es)
    | Lambda (tys, ty, x, e) -> MAst.Lambda (tys, ty, x, aux e)
    | LambdaRec lst ->
      let aux (ty,x,e) = (ty, x, aux e) in
      MAst.LambdaRec (List.map aux lst)
    | Ite (e,t,e1,e2) -> MAst.Ite (aux e, t, aux e1, aux e2)
    | Try es -> MAst.Try (List.map aux es)
    | App (e1,e2) -> MAst.App (aux e1, aux e2)
    | Operation (o, e) -> MAst.Operation (o, aux e)
    | Projection (p, e) -> MAst.Projection (p, aux e)
    | Declare (tys, x, e) -> MAst.Declare (tys, x, aux e)
    | Let (tys, x, e1, e2) when MVariable.is_mutable x ->
      (* [MAst] has no mutable [Let]: the initialization is an assignment like
         any other, so that it can be removed when dead (cf. test [mut_dead_init]) *)
      let assign = Eid.derive id, MAst.VarAssign (x, aux e1) in
      let body = Eid.refresh id, MAst.Seq (assign, aux e2) in
      MAst.Declare (tys, x, body)
    | Let (tys, x, e1, e2) -> MAst.Let (tys, x, aux e1, aux e2)
    | TypeCast (e, ty, c) -> MAst.TypeCast (aux e, ty, c)
    | TypeCoerce (e, ty, c) -> MAst.TypeCoerce (aux e, ty, c)
    | VarAssign (v, e) -> MAst.VarAssign (v, aux e)
    | Loop e -> MAst.Loop (aux e)
    | Seq (e1, e2) -> MAst.Seq (aux e1, aux e2)
    | Alt (settings,es) -> MAst.Alt (settings, List.map aux es)
    | Exc -> Exc
    | PatMatch _ | If _ | While _ | Break | Return _ | Block _ -> assert false
    | Ret _ -> invalid_arg "Expression contains an orphan ret expression."
    in
    (id, e)
  in
  aux t

let eliminate_cf t =
  t
  |> eliminate_pattern_matching
  |> eliminate_if_while_break_return
  |> eliminate_blocks
  |> eliminate_cf

let transform t =
  t
  |> eliminate_cf
  |> Optimize.optimize_dataflow
  |> MAst.to_system_ast
