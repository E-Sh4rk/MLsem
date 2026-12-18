
(** Program variables.

    Variables are identified by identity, never by name: two variables with the
    same display name are distinct. Terms are therefore expected to be already
    alpha-converted, which is what lets [Mlsem_system.Ast.fv] compute free
    variables as "used minus bound" over a whole term.

    @canonical Mlsem_common.Variable *)
module Variable : sig
  type t

  val compare : t -> t -> int
  val equal : t -> t -> bool

  val create : string option -> t
  (** Fresh variable with an optional display name, no location. *)

  val refresh : t -> t
  (** Fresh copy of a variable. The result is a {e distinct} variable that
      {!pp} prints identically — use {!pp_uniq} to tell copies apart. It
      stands for the same variable of the source program (cf.
      {!representant}): a parameter renamed by a transformation, or a snapshot
      of a mutable variable at some program point. Accordingly, the copies of
      a variable share its display name and locations: the [attach_*]
      functions below apply to all of them, whichever is given. A variable
      that is not the same object (e.g. one standing for a part of it) must be
      obtained by {!create}. *)

  val representant : t -> t
  (** The variable its argument was obtained from by {!refresh}, transitively
      (the variable itself if it was obtained by {!create}). Copies of a same
      variable have the same representant. For a variable of the source
      program, it is the one created for it by the parser; a variable created
      by a transformation has no source counterpart, and no location
      ({!get_location} is {!Position.dummy}). *)

  val attach_location : t -> Position.t -> unit
  (** Sets the definition site of the variable (there is only one). *)

  val attach_sig_location : t -> Position.t -> unit
  (** Adds a declaration site (a [val] declaration); a variable may have
      several. *)

  val get_location : t -> Position.t
  (** {!Position.dummy} if no location was attached. *)

  val attach_name_location : t -> Position.t -> unit
  (** Sets where the name is written at the definition site, within the
      definition site's location. *)

  val get_name_location : t -> Position.t
  (** {!Position.dummy} if no name location was attached. *)

  val get_sig_locations : t -> Position.t list

  val attach_assign_location : t -> Position.t -> unit
  (** Adds the location of the name of the variable in an assignment to it
      ([x := e]). *)

  val get_assign_locations : t -> Position.t list
  val get_name : t -> string option

  val pp : Format.formatter -> t -> unit
  (** Prints the display name, which is {e not} injective (see {!refresh}). *)

  val pp_uniq : Format.formatter -> t -> unit
  (** Prints the display name suffixed by the variable's unique id. *)

  val show : t -> string
  val show_uniq : t -> string
end

(** @canonical Mlsem_common.VarMap *)
module VarMap : Map.S with type key=Variable.t

(** @canonical Mlsem_common.VarSet *)
module VarSet : Set.S with type elt=Variable.t
