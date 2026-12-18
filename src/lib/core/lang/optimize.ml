open MAst
open Mlsem_common
open Mlsem_utils
open Mlsem_types
module SA = Mlsem_system.Ast

let eval_order_of_constructor c =
  match c with
  | SA.Tuple _ -> !Config.tuple_eval_order
  | SA.Cons -> !Config.cons_eval_order
  | SA.Rec _ -> !Config.record_eval_order
  | SA.Tag _ | SA.Enum _ -> Config.LeftToRight
  | SA.Meet _ | SA.Join _ | SA.Ternary _ | SA.NoGen | SA.Normalize -> Config.UnknownOrder
  | SA.Voidify _ -> Config.Abortable
  | SA.CCustom c ->
    begin match Hashtbl.find_opt Config.ccustom_eval_order c.cname with
    | None -> Config.UnknownOrder
    | Some o -> o
    end

let eval_order_of_gconstructor c =
  match c with
  | SA.LowerBound | SA.UpperBound -> Config.LeftToRight
  | SA.GCCustom c ->
    begin match Hashtbl.find_opt Config.ccustom_eval_order c.gcname with
    | None -> Config.UnknownOrder
    | Some o -> o
    end

let written_vars e =
  let wv = ref VarSet.empty in
  let aux (_,e) = match e with
  | VarAssign (v,_) -> wv := VarSet.add v !wv
  | _ -> ()
  in
  iter aux e ; VarSet.inter (fv e) !wv

let read_vars e =
  let rv = ref VarSet.empty in
  let aux (_,e) = match e with
  | Var v -> rv := VarSet.add v !rv
  | _ -> ()
  in
  iter aux e ; VarSet.inter (fv e) !rv

(* State of the SSA-like conversion at a given program point.
   - [captured]: mutable variables that may be written from somewhere we cannot
     see (a closure, or the outside for a free variable). Their value is never
     known statically, so they get no snapshot.
   - [immut]: for a mutable variable, the immutable snapshot currently holding
     its value. A read can be redirected to it; the absence of an entry means
     the value is not statically known here.
   - [mut]: for a mutable variable, the mutable aliases created to let a test
     narrow it inside a branch. An assignment must be propagated to all of them.
   - [partitions]: the suggested type decomposition attached to the declaration
     of a mutable variable, carried along so that each new snapshot can inherit
     it. *)
type env = { captured:VarSet.t ; immut:Variable.t VarMap.t ; mut:Variable.t list VarMap.t ; partitions:Ty.t list VarMap.t }

let optimize_dataflow e =
  let snapshots = ref VarSet.empty in
  let hole = Eid.dummy, Hole 0 in
  let fill e elt = fill_hole 0 elt e in
  (* [aux] returns an expression together with the context of definitions it
     must be evaluated in, whose hole is meant to be filled with that very
     expression. A parent that wraps the expression before passing the context
     up makes these definitions scope over more than the expression they were
     created for: the nodes along the hole then denote different objects, and
     must not keep their ids (cf. [Eid.derive]). *)
  let rec hoist (id, e) =
    match e with
    | Hole _ -> (id, e)
    | Let (tys, v, e1, e2) -> Eid.derive id, Let (tys, v, e1, hoist e2)
    | Seq (e1, e2) -> Eid.derive id, Seq (e1, hoist e2)
    | Declare (tys, v, e) -> Eid.derive id, Declare (tys, v, hoist e)
    | _ -> assert false
  in
  let norm env =
    let captured = VarSet.elements env.captured in
    { immut = List.fold_right VarMap.remove captured env.immut ;
      mut = List.fold_right VarMap.remove captured env.mut ;
      captured = env.captured ;
      partitions = env.partitions }
  in
  let add_captured env vs =
    { env with captured=VarSet.union env.captured vs } |> norm
  in
  let restrict_immut env vs =
    { env with immut = List.fold_right VarMap.remove (VarSet.elements vs) env.immut }
  in
  let merge_envs benv nenv =
    let immut = VarMap.merge (fun _ v1 v2 ->
      match v1, v2 with
      | None, None | Some _, None | None, Some _ -> None
      | Some v1, Some v2 when Variable.equal v1 v2 -> Some v1
      | Some _, Some _ -> None
    ) benv.immut nenv.immut in
    let mut = benv.mut in
    let captured = VarSet.union benv.captured nenv.captured in
    (* A variable is bound by a single [Declare], so the two maps cannot associate
       different decompositions to a same variable: keeping either is correct. *)
    let partitions = VarMap.union (fun _ tys _ -> Some tys)
      benv.partitions nenv.partitions in
    { captured ; immut ; mut ; partitions } |> norm
  in
  let merge_envs' benv nenvs =
    List.fold_left merge_envs benv nenvs
  in
  let add_immut env v v' =
    { env with immut = VarMap.add v v' env.immut }|> norm
  in
  let has_immut env v = MVariable.is_mutable v |> not || VarMap.mem v env.immut in
  let get_immut env v = if MVariable.is_mutable v then VarMap.find v env.immut else v in
  let get_muts env v =
    match VarMap.find_opt v env.mut with None -> [] | Some mut -> mut
  in
  let add_mut env v v' =
    { env with mut = VarMap.add v (v'::(get_muts env v)) env.mut }|> norm
  in
  let get_preferred_mut env v = match get_muts env v with hd::_ -> hd | [] -> v in
  let get_partition env v =
    VarMap.find_opt v env.partitions |> Option.value ~default:[]
  in
  let add_immut_def (env, ctx) v e =
    let vimmut = MVariable.refresh MVariable.Immut v in
    snapshots := VarSet.add vimmut !snapshots ;
    let env = add_immut env v vimmut in
    let tys = get_partition env v in
    let ctx = fill ctx (Eid.unique (), Let (tys, vimmut, e, hole)) in
    (env,ctx,vimmut)
  in
  let add_immut_alias (env, ctx) v =
    if has_immut env v then
      (env,ctx,get_immut env v)
    else
      add_immut_def (env, ctx) v (Eid.unique (), Var (get_preferred_mut env v))
  in
  (* As [MAst] has no mutable [Let], the initialization is a [VarAssign]: this
     way, [clean_unused_assigns] can remove it when dead. *)
  let mut_declare eid tys v def =
    let assign = Eid.derive eid, VarAssign (v, def) in
    let body = Eid.unique (), Seq (assign, hole) in
    Eid.unique (), Declare (tys, v, body)
  in
  let add_mut_alias eid (env,ctx) v =
    if has_immut env v then
      let vdef = get_immut env v in
      let vmut = MVariable.refresh (MVariable.kind v) v in
      let env = add_mut env v vmut in
      let ctx = fill ctx
        (mut_declare eid (get_partition env v) vmut (Eid.unique (), Var vdef)) in
      (env,ctx)
    else
      (env,ctx)
  in
  let rec aux env (id, e) =
    let env, ctx, e = match e with
    | Hole _ -> failwith "Unsupported hole."
    | Exc | Void | Value _ -> env, hole, (id, e)
    | Voidify e ->
      let env, e = aux' env e in
      env, hole, (id, Voidify e)
    | Ignore e ->
      let env, ctx, e = aux env e in
      env, hoist ctx, (id, Ignore e)
    | Var v ->
      let env,ctx,v' = add_immut_alias (env,hole) v in
      env, ctx, (id, Var v')
    | Constructor (c, es) ->
      let env, ctx, es = aux_order (eval_order_of_constructor c) env es in
      env, hoist ctx, (id, Constructor (c, es))
    | GConstructor (c, es) ->
      let env, ctx, es = aux_order (eval_order_of_gconstructor c) env es in
      env, hoist ctx, (id, GConstructor (c, es))
    | Lambda (tys, ty, v, e) ->
      let env' = { captured=env.captured ; partitions=env.partitions ;
                   mut=VarMap.empty ; immut=VarMap.empty } in
      let e = aux' env' e |> snd in
      let env = add_captured env (written_vars e) in
      env, hole, (id, Lambda (tys, ty, v, e))
    | LambdaRec lst ->
      let es = List.map (fun (_,_,e) -> e) lst in
      let wv = List.map written_vars es |> List.fold_left VarSet.union VarSet.empty in
      let env = restrict_immut env wv in
      let envs, es = List.map (aux' env) es |> List.split in
      merge_envs' env envs, hole,
      (id, LambdaRec (List.map2 (fun (d,v,_) e -> d,v,e) lst es))
    | Ite (e, ty, e1, e2) ->
      let env, ctx, e = aux env e in
      let narrowed_vars e =
        read_vars e |> VarSet.filter MVariable.is_mutable |> VarSet.elements
      in
      let (env1, ctx1) =
        List.fold_left (add_mut_alias (fst e1)) (env, hole) (narrowed_vars e1) in
      let (env2, ctx2) =
        List.fold_left (add_mut_alias (fst e2)) (env, hole) (narrowed_vars e2) in
      let (env1, e1), (env2, e2) = aux' env1 e1, aux' env2 e2 in
      let e1, e2 = fill ctx1 e1, fill ctx2 e2 in
      merge_envs' env [env1 ; env2], hoist ctx, (id, Ite (e, ty, e1, e2))
    | App (e1, e2) ->
      let env, ctx, es = aux_order !Config.app_eval_order env [e1;e2] in
      env, hoist ctx, (id, App (List.nth es 0, List.nth es 1))
    | Operation (o, e) ->
      let env, ctx, e = aux env e in
      env, hoist ctx, (id, Operation (o, e))
    | Projection (p, e) ->
      let env, ctx, e = aux env e in
      env, hoist ctx, (id, Projection (p, e))
    | Declare (tys, v, e) ->
      let env = { env with partitions=VarMap.add v tys env.partitions } in
      let env, ctx, e = aux env e in
      env, (id, Declare (tys, v, ctx)), e
    | Let (tys, v, e1, e2) ->
      let env, ctx1, e1 = aux env e1 in
      let env, ctx2, e2 = aux env e2 in
      env, fill (hoist ctx1) (id, Let (tys, v, e1, ctx2)), e2
    | TypeCast (e, ty, c) ->
      let env, ctx, e = aux env e in
      env, hoist ctx, (id, TypeCast (e, ty, c))
    | TypeCoerce (e, ty, c) ->
      let env, ctx, e = aux env e in
      env, hoist ctx, (id, TypeCoerce (e, ty, c))
    | VarAssign (v, e) ->
      let env, ctx, e = aux env e in
      let env,ctx,vimmut = add_immut_def (env,hoist ctx) v e in
      let vmuts = get_muts env v in
      let env,ctx = add_mut_alias id (env,ctx) v in
      (* The assignments of [v] and of its aliases are parts of the source
         assignment; the node left in its place represents it. *)
      let assign v = Eid.derive id, VarAssign (v, (Eid.unique (), Var vimmut)) in
      let add_assign e v = Eid.derive id, Seq (e, assign v) in
      let e = List.fold_left add_assign (assign v) vmuts in
      env, ctx, (id, snd e)
    | Loop e ->
      let env = restrict_immut env (written_vars e) in
      let env, e = aux' env e in
      env, hole, (id, Loop e)
    | Seq (e1, e2) ->
      let env, ctx1, e1 = aux env e1 in
      let env, ctx2, e2 = aux env e2 in
      env, fill (hoist ctx1) (id, Seq (e1, ctx2)), e2
    | Try es ->
      let env, ctx, es = aux_parallel env es in
      env, ctx, (id, Try es)
    | Alt (settings, es) ->
      let envs, es = List.map (aux' env) es |> List.split in
      merge_envs' env envs, hole, (id, Alt (settings, es))
    in
    env, ctx, e
  and aux_parallel env es =
    let envs, es = es
      |> List.map (fun e -> e, written_vars e)
      |> Utils.add_others |> List.map (fun ((e,_), es) ->
      let wv = List.map snd es |> List.fold_left VarSet.union VarSet.empty in
      let env = restrict_immut env wv in
      aux' env e
      ) |> List.split in
    merge_envs' env envs, hole, es
  and aux_sequence env es =
    let f (env,ctx,es) e =
      let env', ctx', e' = aux env e in
      env', fill ctx ctx', e'::es
    in
    let env, ctx, es = List.fold_left f (env, hole, []) es in
    env, ctx, List.rev es
  and aux_sequence_rev env es =
    let env, ctx, es = aux_sequence env (List.rev es) in
    env, ctx, List.rev es
  and aux_order order =
    match order with
    | Config.LeftToRight -> aux_sequence
    | Config.RightToLeft -> aux_sequence_rev
    | Config.UnknownOrder | Config.Abortable -> aux_parallel
  and aux' env e =
    let env', ctx, e = aux env e in
    merge_envs env env', fill ctx e
  in
  (* We consider the free variables captured because they may be mutated by external functions *)
  let env = { captured=fv e ; partitions=VarMap.empty ;
              immut=VarMap.empty ; mut=VarMap.empty } in
  let e = aux' env e |> snd in
  e, !snapshots

(* === Cleaning === *)

let captured_vars e =
  let cv = ref VarSet.empty in
  let aux (_,e) = match e with
  | Lambda (_, _, _, e) -> cv := VarSet.union !cv (read_vars e) ; false
  | _ -> true
  in
  iter' aux e ; !cv

let rec clean_unused_assigns e =
  let rec aux
      cv (* Captured variables (may be read at any moment) *)
      rv (* Variables that MAY be read before being written *)
      (id,e) =
    match e with
    | Hole _ -> failwith "Unsupported hole."
    | Exc | Void | Value _ -> (id, e), rv
    | Voidify e ->
      let e, rv' = aux (VarSet.union cv rv) VarSet.empty e in
      (id, Voidify e), VarSet.union rv rv'
    | Ignore e -> let e, rv = aux cv rv e in (id, Ignore e), rv
    | Var v -> (id, Var v), VarSet.add v rv
    | Constructor (c, es) ->
      let es, rv = aux_order (eval_order_of_constructor c) cv rv es in
      (id, Constructor (c, es)), rv
    | GConstructor (c, es) ->
      let es, rv = aux_order (eval_order_of_gconstructor c) cv rv es in
      (id, GConstructor (c, es)), rv
    | Lambda (tys, ty, v, e) ->
      (id, Lambda (tys, ty, v, clean_unused_assigns e)), rv
    | LambdaRec lst ->
      let es = List.map (fun (_,_,e) -> e) lst in
      let rv = List.map read_vars es |> List.fold_left VarSet.union rv in
      let es, rvs = List.map (aux cv rv) es |> List.split in
      (id, LambdaRec (List.map2 (fun (ty,v,_) e -> ty, v, e) lst es)),
      rvs |> List.fold_left VarSet.union rv
    | Ite (e, ty, e1, e2) ->
      let (e1, rv1), (e2, rv2) = aux cv rv e1, aux cv rv e2 in
      let rv = VarSet.union rv1 rv2 in
      let e, rv = aux cv rv e in
      (id, Ite (e,ty,e1,e2)), rv
    | App (e1, e2) ->
      let es, rv = aux_order !Config.app_eval_order cv rv [e1;e2] in
      (id, App (List.nth es 0, List.nth es 1)), rv
    | Operation (o, e) -> let e, rv = aux cv rv e in (id, Operation (o, e)), rv
    | Projection (p, e) -> let e, rv = aux cv rv e in (id, Projection (p, e)), rv
    | Declare (tys, v, e) -> let e, rv = aux cv rv e in (id, Declare (tys, v, e)), rv
    | Let (tys, v, e1, e2) ->
      let e2, rv = aux cv rv e2 in
      let e1, rv = aux cv rv e1 in
      (id, Let (tys, v, e1, e2)), rv
    | TypeCast (e, ty, c) -> let e, rv = aux cv rv e in (id, TypeCast (e, ty, c)), rv
    | TypeCoerce (e, ty, c) -> let e, rv = aux cv rv e in (id, TypeCoerce (e, ty, c)), rv
    | VarAssign (v, e) when VarSet.mem v (VarSet.union cv rv) ->
      let rv = VarSet.remove v rv in
      let e, rv = aux cv rv e in (id, VarAssign (v, e)), rv
    | VarAssign (_, e) ->
      let e, rv = aux cv rv e in
      (id, Ignore e), rv
    | Loop e ->
      let e, rv' = aux (VarSet.union cv rv) (read_vars e) e in
      (id, Loop e), VarSet.union rv rv'
    | Seq (e1, e2) ->
      let e2, rv = aux cv rv e2 in
      let e1, rv = aux cv rv e1 in
      (id, Seq (e1, e2)), rv
    | Try es ->
      let es, rv = aux_parallel_captured cv rv es in
      (id, Try es), rv
    | Alt (settings, es) ->
      let es, rvs = List.map (aux cv rv) es |> List.split in
      let rv = List.fold_left VarSet.union VarSet.empty rvs in
      (id, Alt (settings, es)), rv
  and aux_parallel_captured cv rv es =
    (* rv is considered captured, because expressions may exit before the end *)
    let es, rvs = es
      |> List.map (fun e -> e, read_vars e)
      |> Utils.add_others |> List.map (fun ((e,_), es) ->
      let cv' = List.map snd es |> List.fold_left VarSet.union rv in
      aux (VarSet.union cv cv') VarSet.empty e
      ) |> List.split in
    es, rvs |> List.fold_left VarSet.union rv
  and aux_parallel cv rv es =
    let es, rvs = es
      |> List.map (fun e -> e, read_vars e)
      |> Utils.add_others |> List.map (fun ((e,_), es) ->
      let rv = List.map snd es |> List.fold_left VarSet.union rv in
      aux cv rv e
      ) |> List.split in
    es, rvs |> List.fold_left VarSet.union rv
  and aux_sequence cv rv es =
    let f e (rv, es) =
      let e', rv' = aux cv rv e in
      rv', e'::es
    in
    let rv, es = List.fold_right f es (rv, []) in
    es, rv
  and aux_order order =
    match order with
    | Config.LeftToRight -> aux_sequence
    | Config.RightToLeft -> aux_sequence_rev
    | Config.UnknownOrder -> aux_parallel
    (* Unlike in [optimize_dataflow], abortable evaluation needs more than
       order-insensitivity here. This analysis is backward: a write kills the
       reads that follow it. If evaluation may stop early the write may not
       happen, so those reads must be kept alive — hence the stronger
       [aux_parallel_captured]. The forward analysis has no such issue: fewer
       writes can only invalidate fewer snapshots. *)
    | Config.Abortable -> aux_parallel_captured
  and aux_sequence_rev cv rv es =
    let es, rv = aux_sequence cv rv (List.rev es) in
    List.rev es, rv
  in
  aux
    (VarSet.union (captured_vars e) (fv e (* Global vars *)))
    VarSet.empty e |> fst

(* === Generic cleaning === *)

(* Static over-approximation: [true] means "the type system may reject this
   sub-expression". Only a sub-expression that cannot fail may be dropped, since
   dropping it would also drop the check. *)
let rec can_fail (_,e) =
  match e with
  | Exc | Void | Value _ | Var _ -> false
  | Voidify e | Ignore e | TypeCast (e, _, NoCheck) | TypeCoerce (e, _, NoCheck)
  | Loop e | Declare (_, _, e)  -> can_fail e
  | Let (_, _, e1, e2) | Seq (e1, e2) -> can_fail e1 || can_fail e2
  | Try es | Alt (_, es) -> List.exists can_fail es
  | Ite (e,_,e1,e2) -> can_fail e || can_fail e1 || can_fail e2
  | _ -> true
(* Static over-approximation: [true] means "this sub-expression may have type
   [empty]", i.e. the type system may conclude that evaluation does not return.
   Such a sub-expression must not be dropped either, as that would turn a
   diverging program into a returning one.

   [evs] is the set of immutable variables that may have type [empty]: exactly
   those bound by a *non-partitioned* [Let], since a partitioned one makes all
   its cells — and hence the whole expression — vanish when its definition is
   empty. A read of a mutable variable may always be empty: its content type is
   inferred from all the writes (or fixed by an annotation), regardless of the
   partition of its [Declare], which is dropped by [MAst.to_system_ast].
   Conversely, a non-partitioned [Let] types its body regardless of the type
   of its definition, so only the body matters:
   an empty definition only propagates through the reads of the variable, which
   are covered by the above. A [Seq] is a partitioned [Let] for the type system.
   A [Loop] is typed as a [Voidify] (see [MAst.to_system_ast]): it is never
   empty, even if its body is.
   [Value] is deemed non-empty by convention: a caller that wants to express
   divergence uses [Exc] rather than a value of type [empty]. *)
let rec can_empty evs (_,e) =
  match e with
  | Void | Voidify _ | Loop _ | Value _ -> false
  | Var v -> MVariable.is_mutable v || VarSet.mem v evs
  | Declare (_, _, e) | Ignore e -> can_empty evs e
  | Let ([], _, _, e2) -> can_empty evs e2
  | Let (_, _, e1, e2) | Seq (e1, e2) -> can_empty evs e1 || can_empty evs e2
  | Try es | Alt (_, es) -> List.exists (can_empty evs) es
  | _ -> true
let clean ?(removable=VarSet.empty) e =
  let evs = ref VarSet.empty in
  e |> iter (function
    | (_, Let ([], v, _, _)) -> evs := VarSet.add v !evs
    | _ -> ()) ;
  let evs = !evs in
  let f (id,e) =
    match e with
    | Voidify e when can_fail e |> not -> id, Void
    | Ignore e when (can_fail e |> not) && (can_empty evs e |> not) -> id, Void
    | Seq ((_, Ignore e1), e2) -> id, Seq (e1, e2)
    | Seq (e1, e2) when (can_fail e1 |> not) && (can_empty evs e1 |> not) -> e2
    | Declare (_, v, e) when VarSet.mem v (fv e) |> not -> e
    (* Definitions are kept, unless [removable]: they may serve as probes or
       introduce type variables. *)
    | Let (tys, v, e1, e2) when VarSet.mem v removable
      && (VarSet.mem v (fv e2) |> not) && (can_fail e1 |> not)
      && (List.is_empty tys || (can_empty evs e1 |> not))
      -> e2
    | e -> id, e
  in
  map f e

(* === Type obligations === *)

(* Writing to an annotated mutable variable carries a typing obligation: the
   written value must be a subtype of the declared type. That obligation is
   normally discharged by the type of [MVariable.ref_assign], but the passes
   below may replace every read of the variable by an immutable snapshot and
   then delete the mutable cell altogether, taking the obligation with it.
   So we materialize it as a checked coercion beforehand. *)
let materialize_annot_obligations e =
  let obligation v e =
    match MVariable.kind v with
    | MVariable.AnnotMut gty when GTy.non_gradual gty ->
      Eid.derive (fst e), TypeCoerce (e, gty, SA.CheckStatic)
    | MVariable.AnnotMut gty ->
      let e = (Eid.derive (fst e), TypeCoerce (e, GTy.ub gty |> GTy.mk, SA.CheckStatic)) in
      Eid.unique (), TypeCoerce (e, gty, SA.NoCheck)
    | MVariable.Immut | MVariable.Mut -> e
  in
  let f (id,e) =
    match e with
    | VarAssign (v, e) -> id, VarAssign (v, obligation v e)
    | e -> id, e
  in
  map f e

(* === Main === *)

let optimize_dataflow e =
  let e, snapshots = e |> materialize_annot_obligations |> optimize_dataflow in
  (* Snapshots are not user definitions: those whose assignment turned out
     to be dead may be removed. *)
  e |> clean_unused_assigns |> clean ~removable:snapshots
