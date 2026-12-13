open Advent.Grid.Syntax
module Grid = Advent.Grid

type cell = Empty | Tree

let cell = function
  | '.' -> Empty
  | '#' -> Tree
  | c -> failwith (Printf.sprintf "Invalid cell character: %c" c)

let grid = Grid.read stdin cell

(** Decides whether there is a valid square in [grid] with a corner at [x, y].

    A valid square has all corners in the grid and containing a tree. The side
    is defined by a vector [dx, dy], describing one edge of the square (from the
    first corner to the second corner). Other corners are derived from this
    edge.

    Returns [Some b] if the corners are all in the grid, and [None] otherwise.
    [b] is true iff all corners are also trees. *)
let is_square x y dx dy =
  let open List in
  let open Option.Syntax in
  let+ tl = grid.%[x, y]
  and+ tr = grid.%[x + dx, y + dy]
  and+ br = grid.%[x + dx - dy, y + dx + dy]
  and+ bl = grid.%[x - dy, y + dx] in
  [ tl; tr; bl; br ] |> for_all @@ fun c -> c = Tree

(** Counts the number of valid axis-aligned squares that exist in [grid] with
    their top-left point being [x, y]. *)
let aligned_squares x y =
  let rec aux s acc =
    match is_square x y s 0 with
    | Some true -> aux (s + 1) (acc + 1)
    | Some false -> aux (s + 1) acc
    | None -> acc
  in
  aux 1 0

(** Counts the number of valid squares that exist in [grid] with their top-left
    point being [x, y]. *)
let squares x y =
  let rec aux dx dy acc =
    match is_square x y dx dy with
    | Some true -> aux dx (dy + 1) (acc + 1)
    | Some false -> aux dx (dy + 1) acc
    | None when dy > 0 -> aux (dx + 1) 0 acc
    | None -> acc
  in
  aux 1 0 0

let () =
  Grid.to_seqxy grid
  |> Seq.map (fun (x, y, _) -> aligned_squares x y)
  |> Seq.fold_left ( + ) 0
  |> Printf.printf "Part 1: %d\n%!"

let () =
  Grid.to_seqxy grid
  |> Seq.map (fun (x, y, _) -> squares x y)
  |> Seq.fold_left ( + ) 0
  |> Printf.printf "Part 2: %d\n%!"
