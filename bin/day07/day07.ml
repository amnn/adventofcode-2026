module Graph = Advent.Graph.Make (String)
module StringMap = Map.Make (String)
module StringSet = Set.Make (String)
module Stringtbl = Hashtbl.Make (String)

type node = {
  id : string;
  mutable value : Command.pt option;
  mutable edges : node Command.t list;
}

let graph =
  let nodes = Stringtbl.create 16 in
  let node id =
    match Stringtbl.find_opt nodes id with
    | Some n -> n
    | None ->
        let n = { id; value = None; edges = [] } in
        Stringtbl.add nodes id n;
        n
  in

  let add n c =
    n.edges <- c :: n.edges;
    Command.invert n c |> List.iter @@ fun (m, c) -> m.edges <- c :: m.edges
  in

  Lexing.from_channel stdin
  |> Parser.commands Lexer.token
  |> List.iter (fun (n, c) -> add (node n) (Command.map node c));

  nodes

let rec resolve' ctx n =
  let open StringSet in
  match n.value with
  | Some v -> Some v
  | None when mem n.id ctx -> None
  | None ->
      let ctx = add n.id ctx in
      n.value <- n.edges |> List.find_map (Command.eval (resolve' ctx));
      n.value

let resolve n =
  n |> Stringtbl.find graph |> resolve' StringSet.empty |> Option.get

let p1x, p1y = resolve "SHOVEL"
let () = Printf.printf "Part 1: %d,%d\n%!" p1x p1y
let p2x, p2y = resolve "X"
let () = Printf.printf "Part 2: %d,%d\n%!" p2x p2y
