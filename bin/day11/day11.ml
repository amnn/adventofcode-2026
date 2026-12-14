let commands = Lexing.from_channel stdin |> Parser.commands Lexer.token
let part1 = Command.forward commands 2026
let () = Printf.printf "Part 1: %d\n%!" part1
let part2 = Command.backward commands 2026 |> Ints.arity
let () = Printf.printf "Part 2: %d\n%!" part2
