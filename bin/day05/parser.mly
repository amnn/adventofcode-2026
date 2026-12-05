%token EOF
%token BRA KET
%token MUL DIV
%token ARR
%token OCT BKSP
%token <int> NUM

%start buttons
%type <Button.t list> buttons

%%

button:
    BRA inner KET           { $2 }
;

inner:
    NUM                     { Button.Push $1 }
  | MUL NUM                 { Button.Mul $2 }
  | DIV NUM                 { Button.Div $2 }
  | NUM ARR NUM             { Button.Sub ($1, $3) }
  | OCT                     { Button.Oct }
  | BKSP                    { Button.Bksp }
;

buttons:
    EOF                     { [] }
  | button buttons          { $1 :: $2 }
;
