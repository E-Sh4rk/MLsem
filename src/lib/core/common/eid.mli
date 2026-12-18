(** Identifiers for expressions.

    Every node of an AST carries one, and several analyses are indexed by it
    ([Mlsem_system.Refinement.Refinements], [Mlsem_system.Analyzer]), so
    distinct nodes of a same term must carry distinct ids: a program
    transformation that duplicates a sub-expression must refresh the ids of the
    copies. Each id also records a source location and whether the analyzer may
    report notices about it, so that generated code is not blamed for problems
    the user cannot see. *)

type t

module Set : Set.S with type elt=t
module Map : Map.S with type key=t

val dummy : t
(** Placeholder id, for expressions that do not correspond to any source
    location. It has no location and no notices, and [refresh dummy] is
    [dummy]. *)

val unique : unit -> t
(** Fresh id for generated code: no source location, and notices disabled.
    Only appropriate on nodes that cannot be blamed for a type error. *)

val unique_with_pos : Position.t -> t
(** Fresh id located at [pos], with notices {e enabled}. *)

val generated_with_pos : Position.t -> t
(** Fresh id located at [pos], with notices {e disabled}. *)

val refresh : t -> t
(** Fresh id inheriting the location and the notice flag of its argument. This
    is how a duplicated sub-expression keeps its diagnostics while getting the
    distinct ids the analyses require. Refreshed ids form an equivalence class,
    accessible by calling [eq_class].

    The nodes of a class must all denote the same object, possibly typed in
    different contexts: copies of an expression, or encodings that represent
    it exactly (e.g. the [Meet] of the copies of a function, one per arrow of
    its annotation). A node that only denotes a part of the object, or the
    object under a cast or a coercion, must use {!derive} instead.
    @raise Not_found if the argument was not produced by this module. *)

val derive : t -> t
(** Fresh id inheriting the location and the notice flag of its argument, but
    not its equivalence class: for a node generated from an expression, that
    should be blamed on it, but that does not denote the same object (e.g. the
    expression under a cast, one of its components, or a binder scoping over
    more than it did in the source). [derive dummy] is [dummy].
    @raise Not_found if the argument was not produced by this module. *)

val eq_class : t -> Set.t
(** Equivalence class of an id (cf. [refresh]).
    @raise Not_found if the id was not produced by this module. *)

val representant : t -> t
(** The id the equivalence class of its argument was created with, the others
    being obtained from it by [refresh]. For the class of a source expression,
    it is the id given to that expression by the parser; a class created for
    generated code (cf. [unique], [generated_with_pos], [derive]) has no
    source expression, and its representant is generated too.
    [representant dummy] is [dummy].
    @raise Not_found if the id was not produced by this module. *)

val loc : t -> Position.t
(** @raise Not_found if the id was not produced by this module. *)

val show_notices : t -> bool
(** Whether the analyzer may report notices and unreachability warnings about
    this expression.
    @raise Not_found if the id was not produced by this module. *)

val hash : t -> int
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Format.formatter -> t -> unit    
