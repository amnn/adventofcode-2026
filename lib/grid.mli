(** A 2D Grid of values *)

type 'a t

exception Malformed
(** Raised when an input grid's rows are not all the same width *)

exception Out_of_bounds of int * int
(** Raised when trying to access a position outside the grid bounds. *)

val make : int -> int -> 'a -> 'a t
(** [make rows cols value] creates a grid with [rows] rows and [cols] columns,
    initialized with [value].

    Raises an exception if not all the rows have the same length. *)

val read : in_channel -> (char -> 'a) -> 'a t
(** [read ic f] reads a grid from the input channel [ic], using [f] to convert
    characters to values. *)

val width : 'a t -> int
(** [width grid] returns the number of columns in the grid. *)

val height : 'a t -> int
(** [height grid] returns the number of rows in the grid. *)

val bounded : 'a t -> int -> int -> bool
(** [bounded grid x y] returns true if position (x, y) is within the bounds of
    the grid, and false otherwise. *)

val get : 'a t -> int -> int -> 'a option
(** [get grid x y] returns the value at position (x, y) in the grid if that
    position is in bounds, or `None` otherwise. *)

val set : 'a t -> int -> int -> 'a -> unit
(** [set grid x y value] sets the value at position (x, y) in the grid to
    [value].

    Raises an exception if (x, y) is out of bounds. *)

val update : 'a t -> int -> int -> ('a -> 'a) -> unit
(** [update grid x y f] updates the value at position (x, y) in the grid by
    applying function [f] to the current value.

    Raises an exception if (x, y) is out of bounds. *)

val iterxy : 'a t -> (int -> int -> 'a -> unit) -> unit
(** [iterxy grid f] applies function [f] to each position (x, y) and its value
    in the grid. *)

module Syntax : sig
  val ( .%[] ) : 'a t -> int * int -> 'a option
  (** [grid.%[x, y]] is equivalent to [get grid x y]. *)

  val ( .%[]<- ) : 'a t -> int * int -> 'a -> unit
  (** [grid.%[x, y]<- value] is equivalent to [set grid x y value]. *)

  val ( .$[]<- ) : 'a t -> int * int -> ('a -> 'a) -> unit
  (** [grid.$[x, y]<- f] is equivalent to [update grid x y f]. *)
end
