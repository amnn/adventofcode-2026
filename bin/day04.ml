let colour = function
  | '?' -> 0
  | 'r' -> 1
  | 'o' -> 2
  | 'y' -> 3
  | 'g' -> 4
  | 'b' -> 5
  | 'v' -> 6
  | _ -> failwith "invalid instruction"

let parse line = String.to_seq line |> Seq.map colour |> Array.of_seq

let concat xss =
  xss |> List.to_seq |> Seq.concat_map Array.to_seq |> Array.of_seq

(** Run predicate [p] over [xs] and an overlapping window of [ys] starting at
    offset [o]. The predicate receives [i], [xs.(i)] and [ys.(o + i)] and
    returns a boolean.

    Returns true if the predicate returns true for all overlapping elements, or
    false otherwise. *)
let for_wini xs ys o p =
  let get a i = if Array.length a <= i then None else Some a.(i) in
  let rec loop i =
    match (get xs i, get ys (o + i)) with
    | None, _ -> true
    | _, None -> true
    | Some x, Some y -> p i x y && loop (i + 1)
  in
  loop 0

let instr line =
  let overlay ps o =
    for_wini ps line o @@ fun i p l ->
    match (p, l) with
    | _, 0 -> true
    | 0, l ->
        ps.(i) <- l;
        true
    | p, l -> p = l
  in

  let rec try_from ps o =
    Array.(length line <= o || (overlay ps o && try_from ps (o + length ps)))
  in

  let try_width w = try_from (Array.make w 0) 0 in
  Seq.(ints 1 |> filter try_width |> uncons |> Option.get |> fst)

let input = In_channel.input_lines stdin |> List.map parse
let part1 = input |> List.map instr |> List.fold_left ( + ) 0
let () = Printf.printf "Part 1: %d\n" part1
let part2 = input |> concat |> instr
let () = Printf.printf "Part 2: %d\n" part2
