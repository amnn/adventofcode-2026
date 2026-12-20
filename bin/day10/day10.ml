module Dqueue = Advent.Dqueue
module Grid = Advent.Grid

type cell = Path | Crystal | Robot | Shelter

let of_char = function
  | '.' -> Path
  | '#' -> Crystal
  | '@' -> Robot
  | 'S' -> Shelter
  | c -> failwith (Printf.sprintf "Invalid cell character: %c" c)

let none_or p = function None -> true | Some x -> p x

let find g c =
  let open Grid.Syntax in
  Grid.to_seqxy g
  |> Seq.filter (fun (_, _, c') -> c' = c)
  |> Seq.map (fun (x, y, _) -> (x, y))

let fill g from =
  let open Grid.Syntax in
  let open Grid in
  let w = width g and h = height g in
  let a = w * h in
  let fill = make w h a in

  let frontier = Queue.create () in
  let push d (i, j) =
    if fill.%[i, j] = Some a && g.![i, j] <> Crystal then begin
      fill.%[i, j] <- d;
      Queue.push (i, j) frontier
    end
  in

  Seq.iter (push 0) from;
  while not (Queue.is_empty frontier) do
    let x, y = Queue.pop frontier in
    let d = fill.![x, y] + 1 in
    push d (x + 1, y);
    push d (x - 1, y);
    push d (x, y + 1);
    push d (x, y - 1)
  done;

  fill

let sequential g =
  let open Grid.Syntax in
  let open Grid in
  let dist = find g Robot |> fill g in

  find g Shelter
  |> Seq.map (fun (x, y) -> dist.![x, y])
  |> Seq.fold_left ( + ) 0

let broadcast g =
  let open Grid.Syntax in
  let open Grid in
  (* In all inputs, each robot and its corresponding shelter reside in their
     own walled off column. This fact is used to simplify various tests. *)

  (* Normalize robot and shelter positions by x-coordinate to match them up. *)
  let norm = List.sort (fun (a, _) (b, _) -> compare a b) in
  let robots = find g Robot |> List.of_seq |> norm in
  let shelters = find g Shelter |> List.of_seq |> norm in

  (* Flood fill from the shelters to get a consistent A* search heuristic. *)
  let h = shelters |> List.to_seq |> fill g in
  let h = List.fold_left (fun d (x, y) -> max d  h.![x, y]) 0 in

  let queue = Dqueue.create () in
  Dqueue.add queue (h robots, robots);

  let dists = Hashtbl.create 100 in
  Hashtbl.add dists robots 0;

  (** Update the candidate distance for [robots] to [d] if that is a better
      candidate. *)
  let relax d robots =
    match Hashtbl.find_opt dists robots with
    | Some d' when d >= d' -> ()
    | _ ->
        Hashtbl.replace dists robots d;
        Dqueue.add queue (d + h robots, robots)
  in

  (** Move all robots by [dx, dy]. Robots that cannot obey the instruction
      remain where they are. *)
  let move (dx, dy) =
    List.map @@ fun (x, y) ->
    let x' = x + dx and y' = y + dy in
    if g.%[x', y'] |> none_or (fun c -> c = Crystal) then (x, y) else (x', y')
  in

  let rec aux () =
    let dh, robots = Dqueue.pop_min queue |> Option.get in
    let h = h robots and d = Hashtbl.find dists robots in
    if d + h < dh then aux ()
    else if h = 0 then d
    else begin
      relax (d + 1) (move (+0, -1) robots);
      relax (d + 1) (move (+1, +0) robots);
      relax (d + 1) (move (+0, +1) robots);
      relax (d + 1) (move (-1, +0) robots);
      aux ()
    end
  in

  aux ()

let rec grids () =
  let open Seq in
  let grid = Grid.read stdin of_char in
  if Grid.height grid = 0 then Nil else Cons (grid, grids)

let grids = Seq.memoize grids
let part1 = grids |> Seq.map sequential |> Seq.fold_left ( * ) 1
let () = Printf.printf "Part 1: %d\n%!" part1
let part2 = grids |> Seq.map broadcast |> Seq.fold_left ( * ) 1
let () = Printf.printf "Part 2: %d\n%!" part2
