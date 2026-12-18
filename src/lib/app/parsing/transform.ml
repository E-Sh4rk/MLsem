open Mlsem_common
open Mlsem_types
module MVariable = Mlsem_lang.MVariable
module SA = Mlsem_system.Ast

let expr_to_ast t =
  let open Mlsem_lang.Ast in
  let sugg = Hashtbl.create 100 in
  let get_sugg v =
    match Hashtbl.find_opt sugg v with Some lst -> lst | None -> [Ty.any]
  in
  let add_suggs v tys =
    Hashtbl.replace sugg v (tys@(get_sugg v))
  in
  let rec aux_pat = function
    | PAst.PatType ty -> PType ty
    | PatVar (_, v) -> PVar (get_sugg v, v)
    | PatLit c -> assert (Mlsem_lang.Const.is_approximated c |> not) ; PType (Mlsem_lang.Const.typeof c)
    | PatTag (t, pat) -> PConstructor (PCTag t, [aux_pat pat])
    | PatTuple pats -> PConstructor (PCTuple (List.length pats), List.map aux_pat pats)
    | PatCons (p1, p2) -> PConstructor (PCCons, [aux_pat p1; aux_pat p2])
    | PatRecord (fields, opened) ->
      PConstructor (PCRec (List.map fst fields, opened), fields |> List.map snd |> List.map aux_pat)
    | PatAnd (p1, p2) -> PAnd (aux_pat p1, aux_pat p2)
    | PatOr (p1, p2) -> POr (aux_pat p1, aux_pat p2)
    | PatAssign ((_,v), c) ->
      PAssign (get_sugg v, v, Mlsem_lang.Const.typeof c |> GTy.mk)
  in
  let rec aux_e id e =
    match e with
    | PAst.Magic t -> Value t
    | Const c -> Value (Mlsem_lang.Const.typeof c |> GTy.mk)
    | NoGen e -> Constructor (NoGen, [ aux e ])
    | Var v -> Var v
    | Enum e -> Constructor (Enum e, [])
    | Tag (t, e) -> Constructor (Tag t, [aux e])
    | TagProj (e, t) -> Projection (PiTag t, aux e)
    | Suggest _ -> assert false (* cf. [aux] *)
    | Lambda (x, a, e) ->
      let x' = MVariable.refresh MVariable.Immut x in
      let e = aux e |> rename_fv x x' in
      Lambda (get_sugg x, a, x', e)
    | LambdaRec lst ->
      let lst = lst |> List.map (fun (x,a,e) ->
        x, MVariable.refresh MVariable.Immut x, a, e) in
      let aux (_,x',a,e) =
        a, x', List.fold_left (fun e (x,x',_,_) -> rename_fv x x' e) (aux e) lst
      in
      LambdaRec (List.map aux lst)
    | Ite (e,t,e1,e2) -> Ite (aux e, t, aux e1, aux e2)
    | App (e1,e2) -> App (aux e1, aux e2)
    | Let ((_,x), e1, e2) ->
      let e1, e2 = aux e1, aux e2 in
      Let (get_sugg x, x, e1, e2)
    | Declare ((_,x), e) ->
      let e = aux e in
      Declare (get_sugg x, x, e)
    | Tuple es -> Constructor (Tuple (List.length es), List.map aux es)
    | TupleProj (e, n, i) -> Projection (Pi (n,i), aux e)
    | Cons (e1, e2) -> Constructor (Cons, [aux e1 ; aux e2])
    | Hd e -> Projection (Hd, aux e) | Tl e -> Projection (Tl, aux e)
    | Record lst ->
      Constructor (Rec (List.map fst lst, false), List.map snd lst |> List.map aux)
    | RecordUpdate (e, lbl, None) -> Operation (RecDel lbl, aux e)
    | RecordUpdate (e, lbl, Some e') ->
      Operation (RecUpd lbl, (Eid.derive id, Constructor (Tuple 2, [aux e ; aux e'])))
    | RecordProj (e, str) -> Projection (PiField str, aux e)
    | TypeCast (e, gty, c) -> TypeCast (aux e, gty, c)
    | TypeCoerce (e, gty, c) -> TypeCoerce (aux e, gty, c)
    | VarAssign (v, e) -> VarAssign (v, aux e)
    | PatMatch (e, pats) ->
      PatMatch (aux e, List.map (fun (pat,e) ->
        let e = aux e in (* e must be transformed before the pattern in case of a suggest *)
        (aux_pat pat, e)
        ) pats)
    | Cond (e,t,e1,e2) -> If (aux e, t, aux e1, Option.map aux e2)
    | While (e,t,e1) -> While (aux e, t, aux e1)
    | Seq (e1, e2) -> Seq (aux e1, aux e2)
    | Alt es ->
      let amask = List.init (List.length es) (Fun.const true) in
      let settings =
        { SA.aname="alternatives" ; amask=Fun.const amask ; amask_default=amask } in
      Alt (settings, List.map aux es)
    | Return e -> Return (aux e)
    | Break | Continue -> Break
  and aux (id, e) =
    match e with
    (* A suggestion is only a typing hint: the expression keeps its own id *)
    | PAst.Suggest (v, tys, e) -> add_suggs v tys ; aux e
    | e -> (id, aux_e id e)
  in
  aux t |> Mlsem_lang.Transform.transform
