type 'a t = { width : int; height : int; data : 'a array }

exception Malformed
exception Out_of_bounds of int * int

let make width height value =
  { width; height; data = Array.make (width * height) value }

let copy g = { g with data = Array.copy g.data }

let read ic f =
  let rec lines () =
    let open Seq in
    match In_channel.input_line ic with
    | None | Some "" -> Nil
    | Some line -> Cons (line, lines)
  in

  let lines = List.of_seq lines in
  let height = List.length lines in
  let width = List.(if is_empty lines then 0 else String.length (hd lines)) in
  let process line =
    let open String in
    if length line <> width then raise Malformed;
    line |> to_seq |> Seq.map f
  in
  let data = lines |> List.to_seq |> Seq.concat_map process |> Array.of_seq in
  { width; height; data }

let width g = g.width
let height g = g.height
let idx g x y = (y * g.width) + x
let bounded g x y = 0 <= x && x < g.width && 0 <= y && y < g.height
let get g x y = if bounded g x y then Some g.data.(idx g x y) else None

let set g x y v =
  if bounded g x y then g.data.(idx g x y) <- v
  else raise (Out_of_bounds (x, y))

let update g x y f =
  if bounded g x y then g.data.(idx g x y) <- f g.data.(idx g x y)
  else raise (Out_of_bounds (x, y))

let to_seqxy g =
  let x i = i mod g.width in
  let y i = i / g.width in
  Array.to_seqi g.data |> Seq.map (fun (i, v) -> (x i, y i, v))

let printf f oc g =
  for y = 0 to g.height - 1 do
    for x = 0 to g.width - 1 do
      f oc g.data.(idx g x y)
    done;
    output_char oc '\n'
  done

module Syntax = struct
  let ( .%[] ) g (x, y) = get g x y
  let ( .![] ) g (x, y) = get g x y |> Option.get
  let ( .%[]<- ) g (x, y) v = set g x y v
  let ( .$[]<- ) g (x, y) f = update g x y f
end
