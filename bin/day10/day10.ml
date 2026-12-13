module Grid = Advent.Grid

type cell = Path | Crystal | Robot | Shelter

let of_char = function
  | '.' -> Path
  | '#' -> Crystal
  | '@' -> Robot
  | 'S' -> Shelter
  | c -> failwith (Printf.sprintf "Invalid cell character: %c" c)

let sequential g =
  let open Grid.Syntax in
  let open Grid in
  let fill = make (width g) (height g) 0 in
  let robots =
    to_seqxy g
    |> Seq.filter (fun (_, _, c) -> c = Robot)
    |> Seq.map (fun (x, y, _) -> (x, y))
  in

  robots |> Seq.iter (fun (x, y) -> fill.%[x, y] <- 1);
  let frontier = Queue.of_seq robots in
  let push i j d =
    if fill.%[i, j] = Some 0 && g.![i, j] <> Crystal then begin
      fill.%[i, j] <- d;
      Queue.push (i, j) frontier
    end
  in

  while not (Queue.is_empty frontier) do
    let x, y = Queue.pop frontier in
    let d = fill.![x, y] + 1 in
    push x (y + 1) d;
    push (x + 1) y d;
    push x (y - 1) d;
    push (x - 1) y d
  done;

  to_seqxy g
  |> Seq.filter (fun (_, _, c) -> c = Shelter)
  |> Seq.map (fun (x, y, _) -> fill.![x, y])
  |> Seq.filter (fun d -> d > 0)
  |> Seq.map (fun d -> d - 1)
  |> Seq.fold_left ( + ) 0

let broadcast g = 0

let rec grids () =
  let open Seq in
  let grid = Grid.read stdin of_char in
  if Grid.height grid = 0 then Nil else Cons (grid, grids)

let grids = Seq.memoize grids
let part1 = grids |> Seq.map sequential |> Seq.fold_left ( * ) 1
let () = Printf.printf "Part 1: %d\n%!" part1
let part2 = grids |> Seq.map broadcast |> Seq.fold_left ( * ) 1
let () = Printf.printf "Part 2: %d\n%!" part2
