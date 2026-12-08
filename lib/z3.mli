(** Z3 with convenient integer constructors and constraint syntax. *)

module type S = sig
  type e
  type m
  type s = Deps.Z3.Solver.status
  type t

  val make : unit -> t
  (** Create a new Z3 solver *)

  val constrain : t -> e list -> unit
  (** Add constraints to the solver *)

  val solve : t -> (m, s) result
  (** Solve the constraints in the solver. Returns a model on success, or a
      status on failure. *)

  val eval : m -> e -> string option
  (** Evaluate an expression in a model. Returns None if the expression is not
      assigned by this model.

      The result is expected to be a Real numeral, and is returned as a string.
  *)

  val add : e list -> e
  (** Add multiple expressions together *)

  val mul : e list -> e
  (** Multiply multiple expressions together *)

  (** Operators for constructing Z3 expressions. *)
  module Syntax : sig
    val int : int -> e
    (** An integer literal. *)

    val var : string -> e
    (** A named integer variable. *)

    val ( = ) : e -> e -> e
    val ( + ) : e -> e -> e
    val ( * ) : e -> e -> e
  end
end

module Make () : S
(** Each application creates a fresh context. *)
