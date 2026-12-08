module type S = sig
  type e
  type m
  type s = Deps.Z3.Solver.status
  type t

  val make : unit -> t
  val constrain : t -> e list -> unit
  val solve : t -> (m, s) result
  val eval : m -> e -> string option
  val add : e list -> e
  val mul : e list -> e

  module Syntax : sig
    val int : int -> e
    val var : string -> e
    val ( = ) : e -> e -> e
    val ( + ) : e -> e -> e
    val ( * ) : e -> e -> e
  end
end

module Make () = struct
  open Deps.Z3

  type e = Expr.expr
  type m = Model.model
  type s = Solver.status
  type t = Solver.solver

  let ctx = mk_context []
  let make () = Solver.mk_solver ctx None
  let constrain solver constraints = Solver.add solver constraints

  let solve solver =
    let open Solver in
    let status = check solver [] in
    if status = SATISFIABLE then
      match get_model solver with
      | Some model -> Ok model
      | None -> Error SATISFIABLE
    else Error status

  let eval model expr =
    let open Option.Syntax in
    let+ value = Model.eval model expr true in
    Arithmetic.Real.numeral_to_string value

  let add = Arithmetic.mk_add ctx
  let mul = Arithmetic.mk_mul ctx

  module Syntax = struct
    let int = Arithmetic.Real.mk_numeral_i ctx
    let var = Arithmetic.Real.mk_const_s ctx
    let ( = ) a b = Boolean.mk_eq ctx a b
    let ( + ) a b = add [ a; b ]
    let ( * ) a b = mul [ a; b ]
  end
end
