(** A Cell in the trace grid.

    Each cell is described by a bitset of possible connections to neighbouring
    cells. *)

module Grid = Advent.Grid

(* Fundamental directions *)
let t = 0b1000
let b = 0b0100
let l = 0b0010
let r = 0b0001

(* Connectors, described by their endpoints *)
let tl = t lor l
let tr = t lor r
let br = b lor r
let bl = b lor l
let tb = t lor b
let lr = l lor r

(* All or nothing states *)
let all = t lor b lor l lor r
let none = 0b0000

(** Coordinate deltas with their fundamental directions. *)
let dirs = List.to_seq [ (0, -1, t); (1, 0, r); (0, 1, b); (-1, 0, l) ]

(** The number of connections encoded in this cell *)
let arity c = c land all |> Int.popcount

(** Swap top and bottom, left and right *)
let flip c = ((c land 0b1010) lsr 1) lor ((c land 0b0101) lsl 1)

let of_char = function
  | '.' -> all
  | '#' -> none
  | '|' -> tb
  | '-' -> lr
  | 'J' -> tl
  | 'L' -> tr
  | 'F' -> br
  | '7' -> bl
  | c -> failwith (Printf.sprintf "Invalid cell character: %c" c)

let print oc c =
  output_string oc
    (match c with
    | c when c = all -> "⋅"
    | c when c = none -> "█"
    | c when c = tl -> "┘"
    | c when c = tr -> "└"
    | c when c = bl -> "┐"
    | c when c = br -> "┌"
    | c when c = lr -> "─"
    | c when c = tb -> "│"
    | c -> "?")

let cost = function
  | c when c = tl -> 13
  | c when c = tr -> 11
  | c when c = bl -> 7
  | c when c = br -> 5
  | c when c = lr -> 3
  | c when c = tb -> 2
  | _ -> 0
