type cmp = Lt of int | Gt of int | None
type t = { imm : int; neg : bool; cmp : cmp }

let eval acc { imm; neg; cmp } =
  let compare acc = function
    | Lt n -> acc < n
    | Gt n -> acc > n
    | None -> true
  in
  if not (compare acc cmp) then acc else imm + if neg then -acc else acc

let backprop { imm; neg; cmp } post =
  let inside xs =
    match cmp with
    | Lt n -> Ints.partition n xs |> fun (ls, _, _) -> ls
    | Gt n -> Ints.partition n xs |> fun (_, _, rs) -> rs
    | None -> xs
  in

  let outside xs =
    match cmp with
    | Lt n ->
        let _, p, rs = Ints.partition n xs in
        if p then Ints.union rs (Ints.singleton n) else rs
    | Gt n ->
        let ls, p, _ = Ints.partition n xs in
        if p then Ints.union ls (Ints.singleton n) else ls
    | None -> Ints.empty
  in

  let open Ints.Syntax in
  let fallthrough = outside post in
  let pre = inside (if neg then ~||post +|| imm else post -|| imm) in
  Ints.union pre fallthrough

let forward commands pre = List.fold_left eval pre commands

let backward commands post =
  let post = Ints.singleton post in
  List.fold_right backprop commands post
