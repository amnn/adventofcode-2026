module IntSet = Set.Make (Int)
module Inttbl = Hashtbl.Make (Int)
module Graph = Advent.Graph.Make (Int)

let edges line =
  let a, b = String.split_first ~sep:"-" line |> Option.get in
  let a = int_of_string a in
  String.split_all ~sep:"," b
  |> List.map int_of_string
  |> List.map (fun b -> (a, b))

(** Returns a map of manhattan distances from node [n] in [graph]. *)
let fill graph n =
  let open Inttbl in
  let dists = create 16 in
  let queue = Queue.create () in

  Queue.push (n, 0) queue;
  while not (Queue.is_empty queue) do
    let n, d = Queue.pop queue in
    if not (mem dists n) then begin
      add dists n d;
      Graph.neighbours graph n
      |> List.iter @@ fun (_, m) -> Queue.push (m, d + 1) queue
    end
  done;
  dists

(** Extract the set of nodes that are at distance [p] from the given distance
    table [dt]. *)
let periphery p dt =
  dt |> Inttbl.to_seq
  |> Seq.filter_map (fun (m, d) -> if d = p then Some m else None)
  |> IntSet.of_seq

(** Wrap a folding function so that it works on an optional accumulator value.

    [None] is replaced by [Some b], [Some a] is folded with [b]. *)
let fold1 f a b = match a with None -> Some b | Some a -> Some (f a b)

(** Build up the graph, add edges in both directions since the graph is
    undirected. *)
let graph = Graph.make ()

let () =
  In_channel.input_lines stdin
  |> List.concat_map edges
  |> List.iter @@ fun (a, b) ->
     Graph.add graph a () b;
     Graph.add graph b () a

(** Figure out the dimensions of the grid based on the number of nodes in the
    graph (it is assumed to be a regular grid). *)
let side = Float.(Graph.size graph |> of_int |> sqrt |> to_int)

let () = assert (side * side = Graph.size graph)
let span = side - 1

(** Corner nodes, each with an associated manhattan distance table. *)
let corners =
  Graph.nodes graph
  |> Seq.filter (fun n -> Graph.neighbours graph n |> List.length = 2)
  |> Seq.map (fun n -> (n, fill graph n))

let () =
  corners
  |> Seq.map (fun (_, f) -> periphery span f)
  |> Seq.fold_left (fold1 IntSet.inter) None
  |> Option.get |> IntSet.choose
  |> Printf.printf "Part 1: %d\n"

(** Adjacencies between corners. Each one is a candidate to be the top
    (horizontal) edge of the grid. *)
let adjacencies =
  let concat_map = Fun.flip Seq.concat_map in
  let filter_map = Fun.flip Seq.filter_map in
  concat_map corners @@ fun ((_, f) as tl) ->
  filter_map corners @@ fun ((r, _) as tr) ->
  if Inttbl.find f r = span then Some (tl, tr) else None

(** Calculate coordinates for [n] in the local coordinate system defined by the
    top edge [tl, tr], using the distance tables [f] and [g] for the edge's tips
    [tl] and [tr] respecitvely.

    This definition is derived from a system of linear equations. Let [u, v] be
    the local coordinates of [n], and let [dTL] and [dTR] be distances of [n]
    from [tl] and [tr] respectively:

      {
        dTL =         u  + v
        dTR = (span - u) + v
      }

    Which can be solved for [u] and [v] to give the equations used below. *)
let locate ((tl, f), (tr, g)) n =
  let dTL = Inttbl.find f n in
  let dTR = Inttbl.find g n in
  let u = (dTL - dTR + span) / 2 in
  let v = (dTL + dTR - span) / 2 in
  (u, v)

let anchors = [| (47, 30, 1); (29, 59, 2); (56, 35, 3) |]

let () =
  (* Find the top edge among adjacencies. The correct top edge has a
     coordinate system that preserves the relative positions of the three
     anchor points. *)
  let top_edge =
    adjacencies
    |> Seq.find (fun adj ->
        let x0, y0, n0 = anchors.(0) in
        let i0, j0 = locate adj n0 in
        let x1, y1, n1 = anchors.(1) in
        let i1, j1 = locate adj n1 in
        let x2, y2, n2 = anchors.(2) in
        let i2, j2 = locate adj n2 in
        let d01 = i1 - i0 = x1 - x0 && j1 - j0 = y1 - y0 in
        let d02 = i2 - i0 = x2 - x0 && j2 - j0 = y2 - y0 in
        d01 && d02)
    |> Option.get
  in

  (* Work back from an anchor to find the coordinate of the top-left corner of
     the grid. *)
  let u, v =
    let x, y, n = anchors.(0) in
    let i, j = locate top_edge n in
    (x - i, y - j)
  in

  (* Locate the desired point relative to the top-edge, and then translate it
     by the top-left corner's position. *)
  let i, j = locate top_edge 2026 in
  let x, y = (u + i, v + j) in
  Printf.printf "Part 2: %d,%d\n" x y
