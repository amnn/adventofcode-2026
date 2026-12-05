type t = Push of int | Mul of int | Div of int | Sub of int * int | Oct | Bksp

let sub n m v =
  let rec aux v s p =
    if v = 0 && p > 1 then s
    else
      let v' = v / 10 in
      let d = v mod 10 in
      let d = if d = n then m else d in
      let s' = s + (p * d) in
      aux v' s' (p * 10)
  in
  aux v 0 1

let oct v =
  let rec aux v o p =
    if v = 0 then o
    else
      let v' = v / 8 in
      let d = v mod 8 in
      let o' = o + (p * d) in
      aux v' o' (p * 10)
  in
  aux v 0 1

let eval' value = function
  | Push n -> (value * 10) + n
  | Mul n -> value * n
  | Div n -> value / n
  | Sub (n, m) -> sub n m value
  | Oct -> oct value
  | Bksp -> value / 10

let eval value button =
  let value' = eval' value button in
  if value' < 10000 then value' else value
