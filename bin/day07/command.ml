type pt = int * int

type 'n t =
  | Abs of pt
  | Rel of pt * 'n
  | Mid of 'n * 'n
  | OnL of 'n * 'n
  | OnR of 'n * 'n

let ( +| ) (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let ( -| ) (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)
let ( /| ) (x1, y1) s = (x1 / s, y1 / s)

(** Map [f] over the node type in a command *)
let map f = function
  | Abs p -> Abs p
  | Rel (p, n) -> Rel (p, f n)
  | Mid (l, r) -> Mid (f l, f r)
  | OnL (n, r) -> OnL (f n, f r)
  | OnR (l, n) -> OnR (f l, f n)

(** Returns the inverse edges (if any) for a command (hyper-edge) [c] arriving
    at node [n] *)
let invert n c =
  match (n, c) with
  | _, Abs p -> []
  | n, Rel ((x, y), m) -> [ (m, Rel ((~-x, ~-y), n)) ]
  | n, Mid (l, r) -> [ (l, OnL (n, r)); (r, OnR (l, n)) ]
  | l, OnL (m, r) -> [ (m, Mid (l, r)); (r, OnR (l, m)) ]
  | r, OnR (l, m) -> [ (l, OnL (m, r)); (m, Mid (l, r)) ]

(** [eval e c] evaluates command [c] given a per-node evaluation function [e].

    This function can return [None] if node evaluation returns [None] for any of
    the nodes mentioned in the command.

    Otherwise, it evaluates the command given constituent positions evaluated
    using [e]. *)
let eval e =
  let open Option.Syntax in
  function
  | Abs p -> Some p
  | Rel (xy, n) ->
      let+ nxy = e n in
      xy +| nxy
  | Mid (l, r) ->
      let+ lxy = e l and+ rxy = e r in
      (lxy +| rxy) /| 2
  | OnL (n, r) ->
      let+ nxy = e n and+ rxy = e r in
      nxy +| nxy -| rxy
  | OnR (l, n) ->
      let+ lxy = e l and+ nxy = e n in
      nxy +| nxy -| lxy
