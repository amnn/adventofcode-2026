{
open Parser
}

rule token = parse
  | [' ' '\n']+                   { token lexbuf } (* skip whitespace *)
  | eof                           { EOF }
  | "and"                         { AND }
  | "at"                          { AT }
  | "between"                     { BETWEEN }
  | ','                           { COMMA }
  | "from"                        { FROM }
  | "is"                          { IS }
  | ['A'-'Z']+ as id              { IDENT id }
  | ['+' '-']?['0'-'9']+ as num   { NUM (int_of_string num) }
