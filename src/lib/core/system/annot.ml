open Mlsem_common
open Mlsem_types

let pp_mvarset fmt vs =
  let tvs, rvs = MVarSet.elements vs in
  let pp_sep fmt () = Format.fprintf fmt ",@ " in
  Format.fprintf fmt "{@[<hov>%a%s%a@]}"
    (Format.pp_print_list ~pp_sep TVar.pp) tvs
    (if tvs <> [] && rvs <> [] then ", " else "")
    (Format.pp_print_list ~pp_sep RVar.pp) rvs
let pp_subst fmt _ = Format.pp_print_string fmt "_"

module Annot = struct
  type branch = BType of t | BSkip
  [@@deriving show]
  and inter = t list
  [@@deriving show]
  and part = (Ty.t * t option) list
  [@@deriving show]
  and a =
  | AValue of GTy.t
  | AVar of (Subst.t [@printer pp_subst])
  | AConstruct of t list
  | ALet of t * (MVarSet.t [@printer pp_mvarset]) (* generalized *) * part
  | ALet' of t * (MVarSet.t [@printer pp_mvarset]) (* generalized *) * t
  | AApp of t * t * Ty.t (* result *)
  | AOp of TyScheme.t * (Subst.t [@printer pp_subst]) * t * Ty.t (* result *)
  | AProj of t
  | ACast of GTy.t * t
  | ACoerce of GTy.t * t
  | AIte of t * Ty.t * branch * branch
  | ALambda of GTy.t * t
  | ALambdaRec of (GTy.t * t) list
  | AAlt of t option list
  | AInter of inter
  [@@deriving show]
  and t = { mutable cache: GTy.t option ; ann: a ; refinement: GREnv.t }
  [@@deriving show]

  let substitute s t =
    let rec aux t =
      let ann = match t.ann with
      | AValue t -> AValue (GTy.substitute s t)
      | AVar s' -> AVar (Subst.compose_restr s s')
      | AConstruct ts -> AConstruct (List.map aux ts)
      | ALet (t, gen, ps) -> ALet (aux t, gen, List.map (fun (ty, t) -> Subst.apply s ty, Option.map aux t) ps)
      | ALet' (t1, gen, t2) -> ALet' (aux t1, gen, aux t2)
      | AApp (t1, t2, ty) -> AApp (aux t1, aux t2, Subst.apply s ty)
      | AOp (ts, s', t, ty) ->
        AOp (TyScheme.substitute s ts, Subst.compose_restr s s', aux t, Subst.apply s ty)
      | AProj t -> AProj (aux t)
      | ACast (ty, t) -> ACast (GTy.substitute s ty, aux t)
      | ACoerce (ty, t) -> ACoerce (GTy.substitute s ty, aux t)
      | AIte (t,ty,b1,b2) -> AIte (aux t, Subst.apply s ty, aux_b b1, aux_b b2)
      | ALambda (ty, t) -> ALambda (GTy.substitute s ty, aux t)
      | ALambdaRec lst -> ALambdaRec (List.map (fun (ty,t) -> (GTy.substitute s ty, aux t)) lst)
      | AAlt ts -> AAlt (List.map (Option.map aux) ts)
      | AInter ts -> AInter (List.map aux ts)
    in { cache=Option.map (GTy.substitute s) t.cache ; ann ;
         refinement=GREnv.substitute s t.refinement }
    and aux_b b =
      match b with BSkip -> BSkip | BType t -> BType (aux t)  
    in
    if Subst.bindings1 s = [] && Subst.bindings2 s = [] then t else aux t

  let rec clear_caches t =
    t.cache <- None ;
    match t.ann with
    | AValue _ | AVar _ -> ()
    | AConstruct ts | AInter ts -> List.iter clear_caches ts
    | ALet (t, _, ps) ->
      clear_caches t ;
      List.iter (fun (_, t) -> Option.iter clear_caches t) ps
    | ALet' (t1, _, t2) | AApp (t1, t2, _) -> clear_caches t1 ; clear_caches t2
    | AOp (_, _, t, _) | AProj t | ACast (_, t) | ACoerce (_, t) | ALambda (_, t) ->
      clear_caches t
    | AIte (t, _, b1, b2) ->
      clear_caches t ; clear_caches_b b1 ; clear_caches_b b2
    | ALambdaRec lst -> List.iter (fun (_, t) -> clear_caches t) lst
    | AAlt ts -> List.iter (Option.iter clear_caches) ts
  and clear_caches_b b =
    match b with BSkip -> () | BType t -> clear_caches t

  let nc renv a = { cache=None ; ann=a ; refinement=renv }
end

module Rid = struct
  type t = int
  let dummy = 0
  let create =
    let i = ref 0 in
    fun () -> i := !i + 1 ; !i
  let equal = Int.equal
  let pp fmt i = Format.fprintf fmt "%i" i
end

module rec IAnnot : sig
  type res = NoRes | Default of Rid.t | Res of Rid.t * Ty.t
  type coverage = res * REnv.t
  type branch = BMaybe of t | BType of t | BSkip
  and inter_branch = { coverage: coverage option ; ann: t option }
  and inter = inter_branch list
  and part = (Ty.t * LazyIAnnot.t option) list
  and a =
  | Untyp
  | AVar of (MVarSet.t -> Subst.t)
  | AConstruct of t list
  | ALet of t * MVarSet.t (* generalized *) * part
  | ALet' of t * MVarSet.t (* generalized *) * t
  | AApp of t * t * Ty.t (* result *)
  | AOp of (MVarSet.t -> Subst.t) * t * Ty.t (* result *)
  | AProj of t * Ty.t (* result *)
  | ACast of GTy.t * t
  | ACoerce of GTy.t * t
  | AIte of t * Ty.t * branch * branch
  | ALambda of GTy.t * t
  | ALambdaRec of (GTy.t * t) list
  | AAlt of bool (* masked *) * t option list
  | AInter of inter
  and t =
  | A of Annot.t
  | I of { rid: Rid.t ; ann: a ; refinement: GREnv.t }

  val substitute : Subst.t -> t -> t
  val pp : Format.formatter -> t -> unit
  val pp_a : Format.formatter -> a -> unit
  val pp_coverage : Format.formatter -> coverage -> unit
  val pp_res : Format.formatter -> res -> unit
end = struct
  type res = NoRes | Default of Rid.t | Res of Rid.t * Ty.t
  [@@deriving show]
  type coverage = res * REnv.t
  [@@deriving show]
  type branch = BMaybe of t | BType of t | BSkip
  [@@deriving show]
  and inter_branch = { coverage: coverage option ; ann: t option }
  [@@deriving show]
  and inter = inter_branch list
  [@@deriving show]
  and part = (Ty.t * LazyIAnnot.t option) list
  [@@deriving show]
  and a =
  | Untyp
  | AVar of (MVarSet.t -> Subst.t)
  | AConstruct of t list
  | ALet of t * (MVarSet.t [@printer pp_mvarset]) (* generalized *) * part
  | ALet' of t * (MVarSet.t [@printer pp_mvarset]) (* generalized *) * t
  | AApp of t * t * Ty.t (* result *)
  | AOp of (MVarSet.t -> Subst.t) * t * Ty.t (* result *)
  | AProj of t * Ty.t (* result *)
  | ACast of GTy.t * t
  | ACoerce of GTy.t * t
  | AIte of t * Ty.t * branch * branch
  | ALambda of GTy.t * t
  | ALambdaRec of (GTy.t * t) list
  | AAlt of bool (* masked *) * t option list
  | AInter of inter
  [@@deriving show]
  and t =
  | A of Annot.t
  | I of { rid: Rid.t ; ann: a ; refinement: GREnv.t }
  [@@deriving show]

  let substitute s =
    let rec aux_ann t =
      match t with
      | Untyp -> Untyp
      | AVar f -> AVar f
      | AConstruct ts -> AConstruct (List.map aux ts)
      | ALet (t, gen, ps) ->
        ALet (aux t, gen, List.map (fun (ty, t) -> Subst.apply s ty, Option.map (LazyIAnnot.substitute s) t) ps)
      | ALet' (t1, gen, t2) -> ALet' (aux t1, gen, aux t2)
      | AApp (t1, t2, ty) -> AApp (aux t1, aux t2, Subst.apply s ty)
      | AOp (f, t, ty) -> AOp (f, aux t, Subst.apply s ty)
      | AProj (t, ty) -> AProj (aux t, Subst.apply s ty)
      | ACast (ty, t) -> ACast (GTy.substitute s ty, aux t)
      | ACoerce (ty, t) -> ACoerce (GTy.substitute s ty, aux t)
      | AIte (t,ty,b1,b2) -> AIte (aux t, Subst.apply s ty, aux_b b1, aux_b b2)
      | ALambda (ty, t) -> ALambda (GTy.substitute s ty, aux t)
      | ALambdaRec lst -> ALambdaRec (List.map (fun (ty,t) -> (GTy.substitute s ty, aux t)) lst)
      | AAlt (b,ts) -> AAlt (b, List.map (Option.map aux) ts)
      | AInter bs -> AInter (List.map aux_ib bs)
    and aux t =
      match t with
      | A a -> A (Annot.substitute s a)
      | I t -> I { rid=t.rid ; ann=aux_ann t.ann ;
        refinement=GREnv.substitute s t.refinement }
    and aux_b b =
      match b with
      | BMaybe t -> BMaybe (aux t)
      | BType t -> BType (aux t)
      | BSkip -> BSkip
    and aux_ib { coverage ; ann } =
      let aux_coverage (o,renv) =
        let o = match o with Res (rid,ty) -> Res (rid, Subst.apply s ty) | o -> o in
        let renv = REnv.substitute s renv in
        (o, renv)
      in
      let coverage = Option.map aux_coverage coverage in
      let ann = Option.map aux ann in
      { coverage ; ann }
    in
    if Subst.bindings1 s = [] && Subst.bindings2 s = [] then Fun.id else aux
end
and LazyIAnnot : sig
  type t
  val get : t -> IAnnot.t
  val mk_lazy : (unit -> IAnnot.t) -> t
  val mk : IAnnot.t -> t
  val is_concrete : t -> bool
  val substitute : Subst.t -> t -> t
  val pp : Format.formatter -> t -> unit
end = struct
  type ann' =
  | Concrete of IAnnot.t
  | Potential of (unit -> IAnnot.t)
  type ann = ann' ref
  type v = { ann : ann ; ss : Subst.t list }
  type t = v ref

  let force (ann:ann) : IAnnot.t =
    let iann = match !ann with
    | Concrete ann -> ann
    | Potential f -> f ()
    in
    ann := Concrete iann ; iann
  let get (t:t) =
    let ann = (!t).ann |> force |> List.fold_right IAnnot.substitute (!t).ss in
    t := { ann=ref (Concrete ann) ; ss=[] } ; ann
  let mk_lazy f : t = ref { ann=ref (Potential f) ; ss=[] }
  let mk ann : t = ref { ann=ref (Concrete ann) ; ss=[] }
  let substitute s (t:t) : t =
    ref { ann=(!t).ann ; ss=s::(!t).ss }
  let is_concrete (t:t) =
    match !(!t.ann) with Concrete _ -> true | Potential _ -> false
  let pp fmt (t:t) =
    match !(!t.ann) with
    | Concrete t -> IAnnot.pp fmt t
    | Potential _ -> Format.fprintf fmt "_"
end

module Domain = struct
  type t = IAnnot.coverage list
  [@@deriving show]

  let empty = []
  let add c t = c::t

  let env_to_typ renv =
    let bindings = renv
      |> REnv.bindings |> List.map
        (fun (v, ty) -> (Variable.show_uniq v, (ty, false)))
    in
    Record.mk_open bindings

  let more_specific res1 res2 =
    let open IAnnot in
    match res1, res2 with
    | _, NoRes -> true
    | NoRes, _ -> false
    | (Default rid1 | Res (rid1,_)), Default rid2 -> Rid.equal rid1 rid2
    | Default _, Res _ -> false
    | Res (rid1,ty1), Res (rid2,ty2) ->
      Rid.equal rid1 rid2 && Ty.leq ty1 ty2

  let remove_competing res t =
    match res with
    | IAnnot.NoRes | IAnnot.Default _ -> t
    | IAnnot.Res (rid, ty) ->
      t |> List.filter (fun (res',_) -> match res' with
        | IAnnot.Res (rid',ty') when Rid.equal rid rid' -> Ty.leq ty' ty
        | _ -> true)

  let covers t (res,renv) =
    let b = env_to_typ renv in
    (* The branches of a node with a result (e.g. an application) are
       alternative solutions: a branch whose environment only contains [b] by
       subsumption (e.g. [x: 'x | 'y] for [x: 'x], after ['x := 'x | 'y]) may
       give a less precise result, so only the branches that refine [b] are
       considered. The branches of a type-case split the environment, sometimes
       by instantiation (e.g. ['x := 0]): containing [b] suffices. *)
    let refines = match res with
      | IAnnot.NoRes -> fun _ -> true
      | IAnnot.Default _ | IAnnot.Res _ -> fun renv' -> Ty.leq renv' b
    in
    let a = t
      |> List.filter (fun (res',_) -> more_specific res' res)
      |> List.map (fun (_,renv) -> env_to_typ renv)
      |> List.filter refines
      |> Ty.disj
    in
    Ty.diff b a |> !Config.normalization_fun |> Ty.is_empty
    (* |> (fun res -> if res then Format.printf "%a covers %a@." Ty.pp a Ty.pp b ; res) *)
end
