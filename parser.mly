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
  | EOF { [] }