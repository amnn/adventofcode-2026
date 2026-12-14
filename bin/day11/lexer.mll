{
open Parser
}

rule token = parse
  | [' ' '\n']              { token lexbuf }  (* Skip whitespace *)
  | eof                     { EOF }
  | "acc"                   { ACC }
  | "="                     { EQUAL }
  | ">"                     { GT }
  | "if"                    { IF }
  | "<"                     { LT }
  | "-"                     { MINUS }
  | "+"                     { PLUS }
  | '-'?['0'-'9']+ as num   { NUM (int_of_string num) }
