{
open Parser

let zero = Char.code '0'
}

rule token = parse
  | ' '                     { token lexbuf } (* skip whitespace *)
  | eof | '\n'              { EOF }
  | '['                     { BRA }
  | ']'                     { KET }
  | '*'                     { MUL }
  | '/'                     { DIV }
  | "->"                    { ARR }
  | "oct"                   { OCT }
  | "bksp"                  { BKSP }
  | ['0'-'9'] as num        { NUM (Char.code num - zero) }
