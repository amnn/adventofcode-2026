type t = Abs of int * int | Rel of int * int * string | Mid of string * string

let constrain (module Z : Advent.Z3.S) solver n c =
  let open Z.Syntax in
  let vx n = var (n ^ "x") and vy n = var (n ^ "y") in
  Z.constrain solver
    (match c with
    | Abs (i, j) -> [ vx n = int i; vy n = int j ]
    | Rel (i, j, m) -> [ vx n = vx m + int i; vy n = vy m + int j ]
    | Mid (l, r) -> [ int 2 * vx n = vx l + vx r; int 2 * vy n = vy l + vy r ])
