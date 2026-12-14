module I = Interval

type t = I.t list

let empty = []
let singleton n = [ I.singleton n ]
let arity = List.fold_left (fun acc i -> acc + I.arity i) 0
let neg = List.rev_map I.neg
let add s = List.map (I.add s)
let sub s = List.map (I.sub s)

let rec partition s = function
  | [] -> ([], false, [])
  | (I.{ lo } as i) :: is when s < lo -> ([], false, i :: is)
  | (I.{ hi } as i) :: is when hi <= s ->
      let ls, present, rs = partition s is in
      (i :: ls, present, rs)
  | I.{ lo; hi } :: is when s = lo ->
      let r = I.{ lo = lo + 1; hi } in
      ([], true, r :: is)
  | I.{ lo; hi } :: is when s = hi - 1 ->
      let l = I.{ lo; hi = hi - 1 } in
      ([ l ], true, is)
  | I.{ lo; hi } :: is ->
      let l = I.{ lo; hi = s } in
      let r = I.{ lo = s; hi } in
      ([ l ], true, r :: is)

let rec union is js =
  match (is, js) with
  | is, [] -> is
  | [], js -> js
  | i :: is, j :: js when i.I.hi < j.I.lo -> i :: union is (j :: js)
  | i :: is, j :: js when j.I.hi < i.I.lo -> j :: union (i :: is) js
  | i :: is, j :: js when i.I.hi <= j.I.hi -> union is (I.union i j :: js)
  | i :: is, j :: js -> union (I.union i j :: is) js

module Syntax = struct
  let ( +|| ) is s = add s is
  let ( -|| ) is s = sub s is
  let ( ~|| ) = neg
end
