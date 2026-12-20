module Grid = Advent.Grid

type t = { recurse : char Grid.t; mundane : bool Grid.t }

let rec name ic =
  match In_channel.input_line ic with
  | Some "" -> name ic
  | Some line -> Some (Scanf.sscanf line "Room \"%c\":" Fun.id)
  | None -> None

let read ic =
  let open Option.Syntax in
  let+ name = name ic in
  In_channel.input_line ic |> ignore;
  let recurse = Grid.read ic Fun.id in
  let mundane = Grid.read ic @@ fun c -> c <> '#' in
  (name, { recurse; mundane })

let width { mundane } = Grid.width mundane
let height { mundane } = Grid.height mundane
