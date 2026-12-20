module Chartbl = Hashtbl.Make (Char)
module Dqueue = Advent.Dqueue
module Grid = Advent.Grid

let guard b = if b then Some () else None
let t = 0b1000
let b = 0b0100
let l = 0b0010
let r = 0b0001

(** Computes the shortest path from node [from] to all reachable nodes in
    [graph].

    [graph] is a generic representation of a graph as a function from a node to
    a list of its neighbours, prefixed with their edge weight.

    Returns a hash table mapping nodes to their minimum distance from [from]. *)
let dijkstra graph from =
  let queue = Dqueue.create () in
  let dists = Hashtbl.create 100 in

  let relax d node =
    match Hashtbl.find_opt dists node with
    | Some d' when d >= d' -> ()
    | _ ->
        Hashtbl.replace dists node d;
        Dqueue.add queue (d, node)
  in

  relax 0 from;
  while not (Dqueue.is_empty queue) do
    let d, n = Dqueue.pop_min queue |> Option.get in
    let d' = Hashtbl.find dists n in
    if d = d' then graph n |> List.iter (fun (c, m) -> relax (d + c) m)
  done;

  dists

(** Convert a mundane [grid] into a generic graph.

    Nodes in this graph are the coordinates of edges between cells in [grid].
    The nodes for a graph representing a [w, h] grid, run between [0 <= x <= 2w]
    and [0 <= y <= 2h]. For a cell [x, y]:

    - [2x + 1, 2y    ] is the top edge
    - [2x    , 2y + 1] is the left edge
    - [2x + 2, 2y + 1] is the right edge
    - [2x + 1, 2y + 2] is the bottom edge *)
let mundane grid =
  let open Grid.Syntax in
  function
  (* vertical edges *)
  | i, j when i mod 2 = 0 ->
      [ -1; 1 ]
      |> List.concat_map @@ fun di ->
         let i' = i + di in
         if grid.%[i' / 2, j / 2] = Some true then
           [ (1, (i', j - 1)); (1, (i', j + 1)); (1, (i' + di, j)) ]
         else []
  (* horizontal edges *)
  | i, j when j mod 2 = 0 ->
      [ -1; 1 ]
      |> List.concat_map @@ fun dj ->
         let j' = j + dj in
         if grid.%[i / 2, j' / 2] = Some true then
           [ (1, (i - 1, j')); (1, (i + 1, j')); (1, (i, j' + dj)) ]
         else []
  | _, _ -> failwith "invalid node"

(** Convert a recursive [grid] into a generic graph, using [prev] as the summary
    of the recursive step.

    [grid] is a grid of characters (room names), [prev] is a map from a room and
    a pair of edges to the cost to move from one edge to the other.

    The pair of edges is represented as an integer with exactly two bits set
    (one for each edge): [ObTBLR]. *)
let recurse prev grid =
  let open Grid.Syntax in
  let open Option.Syntax in
  let edges s =
    [ t; b; l; r ]
    |> List.map (fun s' -> s lor s')
    |> List.filter (fun e -> Int.popcount e = 2)
  in

  let move i j = function
    | d when d = t -> (i, j - 1)
    | d when d = b -> (i, j + 1)
    | d when d = l -> (i - 1, j)
    | d when d = r -> (i + 1, j)
    | _ -> failwith "invalid direction"
  in

  let nbrs i j d =
    match grid.%[i / 2, j / 2] with
    | None -> []
    | Some room ->
        edges d
        |> List.filter_map (fun e ->
            let+ dist = Hashtbl.find_opt prev (room, e) in
            (dist, move i j (e land lnot d)))
  in

  function
  (* vertical edges *)
  | i, j when i mod 2 = 0 ->
      [ (-1, r); (1, l) ] |> List.concat_map (fun (di, d) -> nbrs (i + di) j d)
  (* horizontal edges *)
  | i, j when j mod 2 = 0 ->
      [ (-1, b); (1, t) ] |> List.concat_map (fun (dj, d) -> nbrs i (j + dj) d)
  | _, _ -> failwith "invalid node"

(** Compute the summary at the next recursion level based on the summary of the
    [prev] recursion level.

    The summary table is a map from room names in [rooms] and edge pairs to the
    minimum distance between those edges in that room at the previous level.

    [prev] is optional, with [None] signifying the base case. *)
let summarize rooms prev =
  let next = Hashtbl.create 100 in

  let graph =
    match prev with
    | Some prev -> fun Room.{ recurse = r } -> recurse prev r
    | None -> fun Room.{ mundane = m } -> mundane m
  in

  rooms
  |> Chartbl.iter (fun name room ->
      let w = Room.width room in
      let h = Room.height room in
      let t' = (w, 0) and b' = (w, 2 * h) in
      let l' = (0, h) and r' = (2 * w, h) in
      let g = graph room in

      let dt = dijkstra g t' in
      Hashtbl.(find_opt dt l' |> Option.iter (replace next (name, t lor l)));
      Hashtbl.(find_opt dt r' |> Option.iter (replace next (name, t lor r)));
      Hashtbl.(find_opt dt b' |> Option.iter (replace next (name, t lor b)));

      let dl = dijkstra g l' in
      Hashtbl.(find_opt dl r' |> Option.iter (replace next (name, l lor r)));
      Hashtbl.(find_opt dl b' |> Option.iter (replace next (name, l lor b)));

      let dr = dijkstra g r' in
      Hashtbl.(find_opt dr b' |> Option.iter (replace next (name, r lor b)));

      ());

  Some next

let summary rooms =
  let s = summarize rooms in
  let rec aux = function 0 -> s None | n -> s (aux (n - 1)) in
  aux

let rooms = Seq.of_dispenser (fun () -> Room.read stdin) |> Chartbl.of_seq
let dists = summary rooms 9 |> Option.get
let part1 = Hashtbl.find dists ('T', l lor r)
let () = Printf.printf "Part 1: %d\n%!" part1
