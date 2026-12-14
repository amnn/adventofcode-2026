(** A half open integer interval *)

type t = { lo : int; hi : int }

(** Construct a new interval with the given lower- and upper-bound. *)
let make ~lo ~hi = { lo; hi }

(** Construct a new interval containing just one element. *)
let singleton n = { lo = n; hi = n + 1 }

(** The number of elements in this interval. *)
let arity { lo; hi } = hi - lo

(** Returns the smallest interval that subsumes both [a] and [b]. *)
let union a b = { lo = min a.lo b.lo; hi = max a.hi b.hi }

(** [add s i] shifts all the elements in the interval [i] by [s]. *)
let add s { lo; hi } = { lo = lo + s; hi = hi + s }

(** [sub s i] shifts all the elements in the interval [i] by [-s]. *)
let sub s { lo; hi } = { lo = lo - s; hi = hi - s }

(** [k] is in [neg i] iff [-k] is in [i]. *)
let neg { lo; hi } = { lo = 1 - hi; hi = 1 - lo }

module Syntax = struct
  let ( +| ) i s = add s i
  let ( -| ) i s = sub s i
  let ( ~| ) = neg
end
