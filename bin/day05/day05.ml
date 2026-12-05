module IntSet = Set.Make (Int)

let buttons = Lexing.from_channel stdin |> Parser.buttons Lexer.token
let sum set = IntSet.fold ( + ) set 0

let in_depth max =
  let open IntSet in
  let visited = Array.make (max + 1) empty in
  let rec aux depth value =
    let set = visited.(depth) in
    let ext button = button |> Button.eval value |> aux (depth + 1) in
    if not (mem value set) then begin
      visited.(depth) <- add value set;
      if depth < max then List.iter ext buttons
    end
  in
  aux 0 0;
  Array.fold_left IntSet.union empty visited

let reach () =
  let open IntSet in
  let visited = ref empty in
  let rec aux value =
    if not (mem value !visited) then begin
      visited := add value !visited;
      List.iter (fun button -> button |> Button.eval value |> aux) buttons
    end
  in
  aux 0;
  !visited

let part1 = in_depth 3 |> sum
let () = Printf.printf "Part 1: %d\n" part1
let part2 = reach () |> sum
let () = Printf.printf "Part 2: %d\n" part2
