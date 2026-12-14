(** An integer domain represented by a set of intervals. *)

type t

val empty : t
(** The empty domain. *)

val singleton : int -> t
(** Make a new domain that contains only the given integer. *)

val arity : t -> int
(** Return the number of integers in the domain. *)

val neg : t -> t
(** Negate every integer in the domain. *)

val add : int -> t -> t
(** Shift the domain forward by a scalar. *)

val sub : int -> t -> t
(** Shift the domain backward by a scalar. *)

val partition : int -> t -> t * bool * t
(** [partition is n] returns a tuple [(l, present, r)], where [l] is the domain
    of elements strictly less than [n], [present] is true if [n] was in [is],
    and [r] is the domain of elements strictly greater than [n]. *)

val union : t -> t -> t
(** [union a b] contains [i] iff [a] contains [i] or [b] contains [i]. *)

module Syntax : sig
  val ( +|| ) : t -> int -> t
  (** Shift the domain forward by a scalar. *)

  val ( -|| ) : t -> int -> t
  (** Shift the domain backward by a scalar. *)

  val ( ~|| ) : t -> t
  (** Negate every integer in the domain. *)
end
