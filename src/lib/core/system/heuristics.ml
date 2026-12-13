open Mlsem_types

let normalize_empty_abstracts =
  let aux (_, dnf) =
    let has_no_empty lst =
      List.for_all Ty.non_empty lst
    in
    let has_no_pos_empty (ps,_) =
      List.for_all has_no_empty ps
    in
    let remove_neg_empty (ps,ns) =
      ps, List.filter has_no_empty ns
    in
    List.filter has_no_pos_empty dnf |> List.map remove_neg_empty
  in
  Abstract.transform aux


type tally_context = { mono: MVarSet.t ; tvars: MVarSet.t ; res: Ty.t }

(* Whether [ty] has, at top level, a line with positive abstract atoms *)
let has_abstract_atoms ty =
  let res = ref false in
  let aux (_, dnf) =
    if List.exists (fun (ps, _) -> ps <> []) dnf then res := true ;
    dnf
  in
  let _ = Abstract.top_transform aux ty in
  !res

(* If [v] is intersected at top level with abstract atoms in [ty], it is substituted
   by the type it is intersected with, so that it disappears. Writing [ty] as
   [(v & factor) | rest], the part of [factor] already covered by [rest] is removed,
   so that the substitution is as small as possible (the variables of [rest] are
   cleaned beforehand, so that they are not introduced negatively).
   This only matters when [rest] overlaps [factor], as in
   [(v & dict(int,int)) | array(int)], which sstt normalizes to
   [array(int) | v & (dict(int,int) | array(int))]. Such types do not seem to arise
   in practice: a parameter is first refined by its body into [v & t], and factorized
   right away, before any lower bound could add a part outside [v]. *)
let factorize_abstracts vs ty =
  let ty = GTy.lb ty in
  MVarSet.elements1 vs |> List.fold_left (fun s v ->
    let (factor, rest) = TVOp.factorize (TVarSet.singleton v, TVarSet.empty) (Subst.apply s ty) in
    if has_abstract_atoms factor
    then
      let rest = TVOp.bot_instance MVarSet.empty rest in
      Subst.compose (Subst.singleton1 v (Ty.diff factor rest)) s
    else s
  ) Subst.identity

module Position = Sstt.Dependencies.Position

(* A step of a path: a position, or [Loop] for a back edge to a node already on the path. *)
type step = Pos of Position.t | Loop
let compare_step s1 s2 =
  match s1, s2 with
  | Pos p1, Pos p2 -> Position.compare p1 p2
  | Pos _, Loop -> -1
  | Loop, Pos _ -> 1
  | Loop, Loop -> 0

module PathSet = Set.Make(struct
  type t = step list
  let compare = List.compare compare_step
end)

(* For each variable of [ty], the paths (sequences of positions, in the sense of
   [Sstt.Dependencies]) leading from the root of [ty] to its occurrences. The path of
   a row variable ends with the field it occurs in. A recursive type is explored until
   a node repeats on the current path: the variables of this node then get the path
   leading to it, ended by [Loop], as they also occur below it through the cycle.
   For instance, in [lst('a, [any*]) & [any* 'b]], ['a] and ['b] both occur at the head
   of the list, but only ['b] also occurs below the tail, which [Loop] records.
   Also returns the variables that occur at the top level of a node (or of a field)
   together with another variable of the same sort. *)
let positions ty =
  let open Sstt in
  let tvs = ref VarMap.empty and rvs = ref RowVarMap.empty in
  let shared = ref MVarSet.empty in
  let add p = function None -> Some (PathSet.singleton p) | Some ps -> Some (PathSet.add p ps) in
  let rec aux visited path n =
    let avs = Ty.all_vars n in
    if MVarSet.is_empty avs then ()
    else if Dependencies.NodeSet.mem n visited then begin
      let p = List.rev (Loop::path) in
      MVarSet.elements1 avs |> List.iter (fun v -> tvs := VarMap.update v (add p) !tvs) ;
      MVarSet.elements2 avs |> List.iter (fun v -> rvs := RowVarMap.update v (add p) !rvs)
    end else begin
      let visited = Dependencies.NodeSet.add n visited in
      let p = List.rev path in
      let vs = Ty.vars_toplevel n in
      if VarSet.cardinal vs > 1 then shared := MVarSet.union !shared (MVarSet.of_set1 vs) ;
      vs |> VarSet.iter (fun v -> tvs := VarMap.update v (add p) !tvs) ;
      let add_row_vars pos f =
        let vs = Row.all_fields f |> Row.row_vars_toplevel in
        if RowVarSet.cardinal vs > 1 then shared := MVarSet.union !shared (MVarSet.of_set2 vs) ;
        vs |> RowVarSet.iter (fun v -> rvs := RowVarMap.update v (add (p@[Pos pos])) !rvs) in
      let _ = Ty.def n |> VDescr.map (fun d ->
        let _ = Descr.get_records d |> Records.map (fun a ->
          Records.Atom.dom a |> LabelSet.elements |> List.iter (fun lbl ->
            add_row_vars (Position.Field lbl) (Records.Atom.find lbl a)) ;
          add_row_vars Position.Tail a.Records.Atom.tail ; a) in
        d) in
      Dependencies.of_ty n |> Dependencies.PosMap.iter (fun pos ns ->
        Dependencies.NodeSet.iter (aux visited (Pos pos::path)) ns)
    end
  in
  aux Dependencies.NodeSet.empty [] ty ;
  !tvs, !rvs, !shared

(* The signature of a variable gives the paths to its occurrences and its variance.
   Two variables with the same signature play the same role. *)
module Signature = Map.Make(struct
  type t = PathSet.t * [ `Both | `Neg | `Pos | `None ]
  let compare (ps1,v1) (ps2,v2) =
    let rank = function `None -> 0 | `Pos -> 1 | `Neg -> 2 | `Both -> 3 in
    let c = PathSet.compare ps1 ps2 in
    if c <> 0 then c else Int.compare (rank v1) (rank v2)
end)

(* Variables with the same signature are mapped to the first one of their group. *)
let merge_same_signature ~elements ~mk_subst sigs =
  let groups = elements |> List.fold_left (fun acc v ->
    Signature.update (sigs v) (function None -> Some [v] | Some vs -> Some (v::vs)) acc
  ) Signature.empty in
  Signature.fold (fun _ vs acc ->
    match List.rev vs with
    | [] -> acc
    | rep::others -> List.map (fun v -> v, rep) others @ acc
  ) groups [] |> mk_subst

let assimilate_vars vs ty =
  let ty = GTy.lb ty in
  let tvs, rvs, shared = positions ty in
  let vs = MVarSet.diff vs shared in
  let occs find v m = find v m |> Option.value ~default:PathSet.empty in
  let s1 = merge_same_signature ~elements:(MVarSet.elements1 vs)
    ~mk_subst:(fun l -> l |> List.map (fun (v,v') -> v, TVar.typ v') |> Subst.of_list1)
    (fun v -> occs Sstt.VarMap.find_opt v tvs, TVOp.polarity1 v ty) in
  let s2 = merge_same_signature ~elements:(MVarSet.elements2 vs)
    ~mk_subst:(fun l -> l |> List.map (fun (v,v') -> v, RVar.row v') |> Subst.of_list2)
    (fun v -> occs Sstt.RowVarMap.find_opt v rvs, TVOp.polarity2 v ty) in
  Subst.combine s1 s2

(* Within [t], the variables that only occur at top level (except [v] and those of [mono])
   are identified with [v], or with its negation when they occur negatively. *)
let substitute_similar_vars1 mono v t =
  let vs = MVarSet.diff (TVOp.top_vars t) (MVarSet.union (TVOp.strict_vars t) (MVarSet.add1 v mono)) in
  let nt = TVOp.vars_with_polarity1 t |> List.filter_map (fun (v', k) ->
    if MVarSet.mem1 v' vs then
    match k with
    | `Pos -> Some (v', TVar.typ v)
    | `Neg -> Some (v', TVar.typ v |> Ty.neg)
    | `Both -> (* Cases like Bool & 'a \ 'b  |  Int & 'a & 'b *) None
    else None
    )
  in
  Subst.of_list1 nt
let substitute_similar_vars2 mono v row =
  let t = Record.mk' (Row.tail row) [] in
  let vs = MVarSet.diff (TVOp.top_vars t) (MVarSet.union (TVOp.strict_vars t) (MVarSet.add2 v mono)) in
  let nrow = TVOp.vars_with_polarity2 t |> List.filter_map (fun (v', k) ->
    if MVarSet.mem2 v' vs then
    match k with
    | `Pos -> Some (v', RVar.row v)
    | `Neg -> Some (v', (RVar.fty v |> FTy.neg) |> Row.all_fields)
    | `Both -> None
    else None
    )
  in
  Subst.of_list2 nrow

(* When [v] is a variable of the environment, a new variable is not identified
   with [v] if it also occurs in the binding of another variable of the
   environment: that would relate two variables of the environment, which loses
   generality (e.g. [a: b & a ; c: b & c] would become [a: a ; c: a & c], adding
   the constraint [c <= a] between [a] and [c]). *)
let minimize_new_vars ~mono ~tvars sol =
  let mono = MVarSet.union mono tvars in
  let sol_env = Subst.restrict tvars sol in
  let shared_in_env ~mem ~remove v =
    if mem v tvars
    then MVarSet.union mono (remove v sol_env |> Subst.intro)
    else mono
  in
  let minimize_binding1 sol' (v,t) =
    let mono = shared_in_env ~mem:MVarSet.mem1 ~remove:Subst.remove1 v in
    let r = substitute_similar_vars1 mono v t in
    Subst.compose r sol'
  in
  let minimize_binding2 sol' (v,row) =
    let mono = shared_in_env ~mem:MVarSet.mem2 ~remove:Subst.remove2 v in
    let r = substitute_similar_vars2 mono v row in
    Subst.compose r sol'
  in
  let res = List.fold_left minimize_binding1 sol (Subst.bindings1 sol) in
  List.fold_left minimize_binding2 res (Subst.bindings2 sol)

(* Whether the solution [(s1,r1)] is at least as general as [(s2,r2)]. The variables
   of [r1] that are neither in [mono] nor introduced by [s1] in the environment are
   local to [r1]: they are renamed apart and may be instantiated, while everything
   that [(s2,r2)] mentions is kept rigid. *)
let more_general ~mono ~tvars (s1,r1) (s2,r2) =
  let ntvars s = MVarSet.union tvars (Subst.restrict tvars s |> Subst.intro) in
  let mono2 = List.fold_left MVarSet.union MVarSet.empty [ mono ; ntvars s2 ; TVOp.vars r2 ] in
  let ren1 = MVarSet.diff (TVOp.vars r1) (MVarSet.union mono (ntvars s1)) in
  let r1 = Subst.apply (Sstt.Subst.refresh ren1 |> fst) r1 in
  TVOp.decompose mono (Subst.restrict tvars s1) (Subst.restrict tvars s2)
  |> List.exists (fun s' -> TVOp.tally ~record:false mono2 [(Subst.apply s' r1, r2)] <> [])

let remove_subsumed_solutions ~mono ~tvars sols =
  let not_redundant s ss =
    ss |> List.for_all (fun s' -> more_general ~mono ~tvars s' s |> not)
  in
  Mlsem_utils.Utils.filter_among_others not_redundant sols

(* Whether [t] is equivalent to an instance of [t'] *)
let instance_of mono t t' =
  let r, _ = Sstt.Subst.refresh (MVarSet.diff (GTy.fv t') mono) in
  let t' = GTy.substitute r t' in
  let cs = [ (GTy.lb t', GTy.lb t) ; (GTy.lb t, GTy.lb t') ] in
  let cs = if GTy.non_gradual t && GTy.non_gradual t' then cs
    else (GTy.ub t', GTy.ub t)::(GTy.ub t, GTy.ub t')::cs in
  TVOp.tally ~record:false (MVarSet.union mono (GTy.fv t)) cs
  |> List.is_empty |> not

let prune_redundant_branches mono lst =
  let branches = lst |> List.mapi (fun i (t,_) ->
    let fv = GTy.fv t in
    let nvars = List.length (MVarSet.elements1 fv) + List.length (MVarSet.elements2 fv) in
    i, t, nvars
  ) in
  (* A branch is only removed in favour of a branch with no more variables, so that
     the type gets simpler. Among branches that are instances of each other and
     have as many variables, [filter_among_others] keeps the first one. *)
  let nvars (_,_,n) = n in
  let kept = branches
    |> List.stable_sort (fun b1 b2 -> Int.compare (nvars b1) (nvars b2))
    |> Mlsem_utils.Utils.filter_among_others (fun ((_,t,_) as b) others ->
      others |> List.for_all (fun ((_,t',_) as b') -> nvars b' > nvars b || not (instance_of mono t t')))
    |> List.map (fun (i,_,_) -> i)
  in
  lst |> List.filteri (fun i _ -> List.mem i kept) |> List.map snd

let instantiate_single_polarity mono ty =
  if MVarSet.subset (GTy.fv ty) mono then Subst.identity
  else TVOp.clean_subst' ~dir:`Bot mono [GTy.lb ty ; GTy.ub ty]
