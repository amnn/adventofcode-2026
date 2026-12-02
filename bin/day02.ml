let instr = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "invalid instruction"

let dist start finish =
  let jump = if finish <= start then 6 else 0 in
  jump + finish - start

let traverse prog =
  let update (p, d) i = (i, d + dist p i) in
  prog |> Seq.fold_left update (0, 0) |> snd

let maximise prog =
  let counts = Array.make 6 0 in
  prog |> Seq.iter (fun i -> counts.(i) <- counts.(i) + 1);

  let update (p, d) i =
    match counts.(i) with 0 -> (p, d) | c -> (i, d + dist p i + ((c - 1) * 6))
  in

  [ 0; 5; 4; 3; 2; 1 ] |> List.fold_left update (0, 0) |> snd

let prog = read_line () |> String.to_seq |> Seq.map instr
let part1 = traverse prog
let () = Printf.printf "Part 1: %d\n" part1
let part2 = maximise prog
let () = Printf.printf "Part 2: %d\n" part2
