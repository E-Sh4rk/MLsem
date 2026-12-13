(** Heuristics used by the type inference (cf. {!Mlsem_system.Config}). *)

open Mlsem_types

val normalize_empty_abstracts : Ty.t -> Ty.t
(** Removes from [ty] the abstract-type atoms that have an empty parameter:
    positive occurrences make their whole conjunction empty, negative ones are
    dropped as vacuous. This encodes the assumption that an abstract type with an
    empty parameter is uninhabited (there is no value of type [ref(empty)], say),
    which is {e not} a neutral simplification: it is only sound for abstract types
    whose parameters are genuinely inhabited-by-construction.
    Suitable as {!Mlsem_system.Config.normalization_fun}. *)

type tally_context = { mono: MVarSet.t ; tvars: MVarSet.t ; res: Ty.t }
(** Context of the tallying call whose solutions are being normalized: the
    monomorphic variables, the variables of the environment, and the type whose
    instance is being computed. *)

val factorize_abstracts : MVarSet.t -> GTy.t -> Subst.t
(** [factorize_abstracts vs ty] substitutes each type variable of [vs] that is
    intersected at top level with abstract atoms in [ty] by the type it is
    intersected with, so that it disappears: [α & array(int)] becomes [array(int)].
    Writing [ty] as [(α & t1) | t2], [α] is substituted by [t1] minus the part already
    covered by [t2] (whose variables are cleaned first): for
    [(α & dict(int,int)) | (β & ref(int)) | array(int)], this gives [α ↦ dict(int,int)]
    and [β ↦ ref(int)].
    Used on the types of parameters and let-bindings when they are added to the
    environment, it prevents them from being refined later into
    intersections of abstract types such as [array(int) & array(bool)]
    (cf. {!Mlsem_system.Config.factorize_abstracts}). *)

val assimilate_vars : MVarSet.t -> GTy.t -> Subst.t
(** [assimilate_vars vs ty] maps each variable of [vs] to another variable of [vs]
    that occurs in [ty] at exactly the same positions and with the same variance,
    if any. A position is a path in the sense of [Sstt.Dependencies.Position]: for
    instance, occurrences in [C('a) & C('b)] or [('a, any) & ('b, any)] are at the
    same position. Occurrences reached through a recursive type are recorded too
    (as a back edge to the repeated node).
    Variables occurring at the top level of a node (or of a record field) together
    with another variable of the same sort, as in ['a & int | 'b & bool], are
    combined by connectives rather than being at the same place: they are never
    assimilated.
    Used on the types of parameters and let-bindings when they are added to the
    environment (cf. {!Mlsem_system.Config.assimilate_vars}). *)

val minimize_new_vars : mono:MVarSet.t -> tvars:MVarSet.t -> Subst.t -> Subst.t
(** [minimize_new_vars ~mono ~tvars s] simplifies a solution [s] of a tallying
    instance by getting rid of the fresh variables it introduces when they merely
    stand for the variable they substitute: in a binding [v ↦ t], a variable of [t]
    that occurs only at top level (not under a constructor), with a single
    polarity, and that is neither in [mono] nor in [tvars] (the variables of the
    environment), is identified with [v] (or with its negation if it occurs
    negatively). For instance, [v ↦ v' & int] becomes [v ↦ v & int].
    Row variables are treated likewise, by looking at the tail of the row.
    When [v] is in [tvars], a fresh variable that also occurs in the binding of
    another variable of [tvars] is left alone: identifying it with [v] would
    relate two variables of the environment.
    The result is an instance of [s] (obtained by substituting fresh variables of
    its codomain), hence still a solution of the same constraints.
    Used on the solutions of every tallying instance of the reconstruction. *)

val remove_subsumed_solutions : mono:MVarSet.t -> tvars:MVarSet.t
  -> (Subst.t * Ty.t) list -> (Subst.t * Ty.t) list
(** [remove_subsumed_solutions ~mono ~tvars sols] removes from a list of
    solutions of a tallying instance, each paired with the instance [r] of the
    type being computed, the ones that are less general than another.
    [(s1,r1)] is at least as general as [(s2,r2)] if, on the variables of the
    environment [tvars], [s2] is an instance of [s1] (cf. {!TVOp.decompose}), and if
    that instance of [r1] has an instance that is a subtype of [r2]. Only the
    variables of [r1] that are neither in [mono] nor introduced by [s1] in the
    environment may be instantiated in [r1].
    Among solutions that are as general as each other, the first one is kept.
    The order of the remaining solutions is preserved. *)

val prune_redundant_branches : MVarSet.t -> (GTy.t * 'a) list -> 'a list
(** [prune_redundant_branches mono branches] removes the redundant branches of an
    intersection, given as the type of each branch paired with some payload (the
    payloads of the remaining branches are returned, in their original order).
    A branch is redundant if its type is equivalent to an instance of the type of
    another branch that has no more variables, so that the intersection gets
    simpler (the variables of [mono] are not instantiated). Among branches that
    are instances of each other and have as many variables, the first one is
    kept. Each branch is compared separately: this is sound for type schemes read
    as the intersection of their instances.
    Used when an expression is typed by an intersection of derivations
    (cf. {!Mlsem_system.Config.prune_redundant_branches}). *)

val instantiate_single_polarity : MVarSet.t -> GTy.t -> Subst.t
(** [instantiate_single_polarity mono ty] maps the variables of [ty] that are not
    in [mono] and only occur in output positions (resp. input positions) to
    [empty] (resp. [any]), when this yields a smaller instance of [ty] (cf.
    {!TVOp.clean_subst'}). The same substitution is used for both bounds of [ty],
    so that their subtyping relation is preserved.
    Used on the type of an expression, with [mono] containing the variables of the
    environment, as soon as the expression is typed
    (cf. {!Mlsem_system.Config.instantiate_single_polarity}). *)
