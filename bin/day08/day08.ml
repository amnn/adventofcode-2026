(** Generate the password for the given seed, starting position, and length.

    The password is a snippet of length [length] starting at position [start] of
    a stream. The stream is generated recursively, starting from the characters
    in [seed].

    At step [i = 1, 2, ...] of the recursion, the range [stream[i - 1, 2i - 1]]
    is copied, reversed and appended to the stream.

    Rather than pumping this recursion from the seed, this function generates
    the password one character at a time, using a recursion to compute
    [char_at i] for any [i] based on the observation that any index [i] can be
    uniquely represented as:

    {v
      i = N + k(k + 1) / 2 + j
      where
        0 <= j <= k
    v}

    [k + 1] is the step of the recursion that introduced that character, and [j]
    is its index within that step, so the character is a copy of the character
    at index [2k - j] (a smaller index).

    [k] is the largest integer such that [k(k + 1) / 2 <= x = i - n]; the floor
    of the positive solution to the following quadratic:

    {v
      k(k + 1) / 2 = x
      k^2 + k - 2x = 0
      k = (√(1 + 8x) - 1) / 2
    v}

    Recursion bottoms out when [i < n], in which case the character comes
    directly from the seed. *)
let password seed start len =
  let n = String.length seed in
  let isqrt' i = i |> float_of_int |> sqrt in
  let rec char_at i =
    if i < n then seed.[i]
    else
      let i = i - n in
      let k = (isqrt' ((8 * i) + 1) -. 1.) /. 2. |> int_of_float in
      let j = i - (k * (k + 1) / 2) in
      char_at ((2 * k) - j)
  in

  String.init len @@ fun i -> char_at (start + i - 1)

let seed = Scanf.scanf "Seed: %s\n" Fun.id
let start = Scanf.scanf "Password start: %d\n" Fun.id
let length = Scanf.scanf "Password length: %d" Fun.id
let part1 = password seed start length
let () = Printf.printf "Part 1: %s\n%!" part1
let part2 = password seed (100000000000000 + start) length
let () = Printf.printf "Part 2: %s\n%!" part2
