module Z = Advent.Z3.Make ()

let solver = Z.make ()

let () =
  Lexing.from_channel stdin
  |> Parser.commands Lexer.token
  |> List.iter @@ fun (n, c) -> Command.constrain (module Z) solver n c

let model =
  match Z.solve solver with
  | Ok m -> m
  | Error s ->
      failwith (Printf.sprintf "Z3 failed: %s" (Z3.Solver.string_of_status s))

let coord n =
  let open Z.Syntax in
  var n |> Z.eval model |> Option.get

let p1x = coord "SHOVELx"
let p1y = coord "SHOVELy"
let () = Printf.printf "Part 1: %s,%s\n%!" p1x p1y
let p2x = coord "Xx"
let p2y = coord "Xy"
let () = Printf.printf "Part 2: %s,%s\n%!" p2x p2y
