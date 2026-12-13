module Grid = Advent.Grid
open Grid.Syntax
open Option.Syntax

let guard b = if b then Some () else None
let get grid x y = Grid.get grid x y |> Option.value ~default:Cell.none
let ( .?[] ) grid (x, y) = get grid x y

(** The coordinates of neighbouring cells, along with their constraints from
    [grid] and the direction they are relative to [x, y]. *)
let neighbours g x y =
  Cell.dirs
  |> Seq.map @@ fun (dx, dy, d) ->
     let nx, ny = (x + dx, y + dy) in
     (nx, ny, g.?[nx, ny], d)

(** An upperbound on connections into [x y]. A valid connector for this cell
    must connect to two of these neighbours *)
let upperbound g x y =
  let open Cell in
  neighbours g x y
  |> Seq.map (fun (_, _, n, d) -> n land flip d |> flip)
  |> Seq.fold_left ( lor ) none

(** A lowerbound on connections into [x y]. A valid connection for this cell
    must connect to all of these neighbours. *)
let lowerbound g x y =
  let open Cell in
  neighbours g x y
  |> Seq.filter (fun (_, _, n, _) -> arity n = 2)
  |> Seq.map (fun (_, _, n, d) -> n land flip d |> flip)
  |> Seq.fold_left ( lor ) none

let cost grid =
  Grid.to_seqxy grid
  |> Seq.map (fun (x, y, v) -> (1 + y + (1000 * x)) * Cell.cost v)
  |> Seq.fold_left ( + ) 0

(** Propagates constraints through grid [g] starting from the cells in [from]
    (represented as x, y coordinates).

    The grid is assumed to be consistent at the start of propagation, except in
    the vicinity of [from].

    This function does not modify [g], but returns a copy with constraints
    propagated if the result is consistent. Otherwise [None] is returned. *)
let propagate from g =
  let open Cell in
  let open Seq in
  let g = Grid.copy g in
  let queue = Queue.create () in
  let push (x, y) = if arity g.?[x, y] > 2 then Queue.push (x, y) queue in

  let rec aux () =
    if Queue.is_empty queue then Some g
    else
      let x, y = Queue.pop queue in
      let v = g.![x, y] in

      (* There must be at least two valid connections *)
      let ub = v land upperbound g x y in
      let* () = guard (arity ub >= 2) in

      (* There cannot be more than two required connections *)
      let lb = lowerbound g x y in
      let* () = guard (arity lb <= 2) in

      (* The current value must accommodate all required connections *)
      let* () = guard (v land lb = lb) in

      let v' = if arity lb = 2 then lb else ub in
      if v' <> v then begin
        g.%[x, y] <- v';
        Seq.(dirs |> map (fun (dx, dy, _) -> (x + dx, y + dy)) |> iter push)
      end;

      aux ()
  in

  Seq.iter push from;
  aux ()

(** Finds an arbitrary cycle in [g] involving at least one cell in [from]
    represented as x, y coordinates.

    A cycle must be composed entirely of constrained cells (i.e. cells with
    exactly two connections).

    Returns its [Some length] if there is a cycle, or [None] otherwise. *)
let cycle from g =
  let open Cell in
  let open Grid in
  let visit = make (width g) (height g) false in

  let rec continue x y i j d len =
    let d = flip d in
    let v = g.![i, j] in
    if (x, y) = (i, j) then Some len
    else
      let* () = guard (arity v = 2) in
      let* () = guard (v land d > 0) in
      let* () = guard (not visit.![i, j]) in
      visit.%[i, j] <- true;
      match v land lnot d with
      | c when c = t -> continue x y i (j - 1) t (len + 1)
      | c when c = b -> continue x y i (j + 1) b (len + 1)
      | c when c = l -> continue x y (i - 1) j l (len + 1)
      | c when c = r -> continue x y (i + 1) j r (len + 1)
      | _ -> None
  in

  let start x y =
    let* v = g.%[x, y] in
    let* () = guard (arity v = 2) in
    let* () = guard (not visit.![x, y]) in
    let* dx, dy, d = dirs |> Seq.find (fun (_, _, d) -> v land d > 0) in
    visit.%[x, y] <- true;
    continue x y (x + dx) (y + dy) d 1
  in

  from |> Seq.find_map (fun (x, y) -> start x y)

(** Try to fully connect the grid [g] using backtracking search.

    Returns [Some g'] if a valid solution is found, or [None] if no solution
    exists. *)
let connect g =
  let open Cell in
  let open Grid in
  let traces =
    to_seqxy g
    |> Seq.filter (fun (_, _, v) -> arity v > 0)
    |> Seq.map (fun (x, y, _) -> (x, y))
  in

  let target = Seq.length traces in
  let rec aux from g =
    let* g' = propagate from g in
    let changed =
      to_seqxy g'
      |> Seq.filter (fun (x, y, v) -> g.![x, y] <> v)
      |> Seq.map (fun (x, y, _) -> (x, y))
    in

    (* If there is a cycle that covers all traces, we're done. If there is a
       cycle that doesn't cover all traces then it's impossible to find a full
       cycle, so we must backtrack. Otherwise we need to try eliminating a
       candidate. *)
    match cycle changed g' with
    | Some len when len = target -> Some g'
    | Some _ -> None
    | None ->
        let open Seq in
        (* The choice of cell here could be cleverer but picking the first
           unconstrained one works well enough. *)
        let* x, y, v = to_seqxy g' |> find (fun (_, _, v) -> arity v > 2) in
        let ub = upperbound g' x y in
        let lb = lowerbound g' x y in
        dirs
        |> find_map @@ fun (_, _, d) ->
           let* () = guard (ub land d > 0) in
           let* () = guard (lb land d = 0) in
           g'.%[x, y] <- v land lnot d;
           let nbrs = neighbours g' x y |> map (fun (i, j, _, _) -> (i, j)) in
           aux nbrs g'
  in

  aux traces g

let grid = Grid.read stdin Cell.of_char
let coords = Grid.to_seqxy grid |> Seq.map (fun (x, y, _) -> (x, y))
let part1 = grid |> propagate coords |> Option.get |> cost
let () = Printf.printf "Part 1: %d\n%!" part1
let part2 = grid |> connect |> Option.get |> cost
let () = Printf.printf "Part 2: %d\n%!" part2
