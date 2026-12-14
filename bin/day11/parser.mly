%token EOF
%token ACC
%token EQUAL
%token GT
%token IF
%token LT
%token MINUS
%token PLUS
%token <int> NUM

%start commands
%type <Command.t list> commands

%%

command:
    operation IF condition  { Command.{ $1 with cmp = $3 } }
  | operation               { $1 }
;

operation:
    ACC PLUS NUM            { Command.{ imm = $3; neg = false; cmp = None; } }
  | NUM MINUS ACC           { Command.{ imm = $1; neg = true; cmp = None; } }

condition:
    ACC GT NUM              { Command.Gt $3 }
  | ACC LT NUM              { Command.Lt $3 }

commands:
    EOF                         { [] }
  | ACC EQUAL command commands  { $3 :: $4 }
;
