%{
  open Ast
%}

%token EOF
%token BAISSER_PINCEAU LEVER_PINCEAU AVANCER TOURNER
%token POINT_VIRGULE
%token <int> NOMBRE /* <int> pour un nombre entier */
%token PLUS MOINS MULT DIV
%token PAR_G PAR_D /* Pour les parenthèses */

/* Priorités mathématiques*/
%left PLUS MOINS
%left MULT DIV

%start<Ast.programme> main

%%

main:
  | b = bloc_instructions; EOF { b }

// Un bloc d'instructions
bloc_instructions :
  | { [] } /* Mot vide (epsilon) */
  | i = instruction; POINT_VIRGULE; b = bloc_instructions {i :: b }

// Instructions possibles
instruction :
  | BAISSER_PINCEAU {BaisserPinceau}
  | LEVER_PINCEAU {LeverPinceau}
  | AVANCER; e = expression { Avancer e }
  | TOURNER; e = expression { Tourner e }

// Expressions mathématiques :
expression :
  | n = NOMBRE { Nombre n }
  | PAR_G; e = expression; PAR_D { e }
  | e1 = expression; PLUS; e2 = expression { Op(e1, Add, e2)}
  | e1 = expression; MOINS; e2 = expression { Op(e1, Sub, e2)} 
  | e1 = expression; MULT; e2 = expression { Op(e1, Mul, e2)} 
  | e1 = expression; DIV; e2 = expression { Op(e1, Div, e2)} 