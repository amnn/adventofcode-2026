module Inttbl = Hashtbl.Make (Int)

let counts = Inttbl.create 100

let rec each_line f =
  match input_line stdin with
  | line ->
      f line;
      each_line f
  | exception End_of_file -> ()

let fst k =
  Inttbl.to_seq counts |> List.of_seq
  |> List.sort (fun (_, a) (_, b) -> compare b a)
  |> List.take k

let lst k =
  Inttbl.to_seq counts |> List.of_seq
  |> List.sort (fun (_, a) (_, b) -> compare a b)
  |> List.take k

let () =
  each_line @@ fun line ->
  let n = int_of_string line in
  let prev = Option.value ~default:0 (Inttbl.find_opt counts n) in
  Inttbl.replace counts n (prev + 1)

let part1 = fst 3 |> List.fold_left (fun acc (n, _) -> acc * n) 1
let () = Printf.printf "Part 1: %d\n" part1
let part2 = lst 3 |> List.fold_left (fun acc (n, _) -> acc * n) 1
let () = Printf.printf "Part 2: %d\n" part2
