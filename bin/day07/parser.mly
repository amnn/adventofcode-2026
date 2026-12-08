%token EOF
%token AND
%token AT
%token BETWEEN
%token COMMA
%token FROM
%token IS
%token <string> IDENT
%token <int> NUM

%start commands
%type <(string * string Command.t) list> commands

%%

command:
    IDENT IS instr        { ($1, $3) }
;

instr:
    AT point                { Command.Abs $2 }
  | point FROM IDENT        { Command.Rel ($1, $3) }
  | BETWEEN IDENT AND IDENT { Command.Mid ($2, $4) }
;

point:
    NUM COMMA NUM           { ($1, $3) }
;

commands:
    EOF                     { [] }
  | command commands        { $1 :: $2 }
;
