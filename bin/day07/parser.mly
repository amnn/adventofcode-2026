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
%type <(string * Command.t) list> commands

%%

command:
    IDENT IS instr        { ($1, $3) }
;

instr:
    AT point                { Command.Abs (fst $2, snd $2) }
  | point FROM IDENT        { Command.Rel (fst $1, snd $1, $3) }
  | BETWEEN IDENT AND IDENT { Command.Mid ($2, $4) }
;

point:
    NUM COMMA NUM           { ($1, $3) }
;

commands:
    EOF                     { [] }
  | command commands        { $1 :: $2 }
;
