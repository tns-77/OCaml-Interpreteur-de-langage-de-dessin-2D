%{
  open Ast
%}

%token EOF
%token BAISSER_PINCEAU LEVER_PINCEAU AVANCER TOURNER
%token POINT_VIRGULE
%token <int> NOMBRE /* <int> pour un nombre entier */
%token PLUS MOINS MULT DIV
%token PAR_G PAR_D /* Pour les parenthèses */

%token COULEUR_PINCEAU LARGEUR_PINCEAU
%token NOIR ROUGE BLEU VERT JAUNE

%token <string> HEXCODE

%token VAR EGAL
%token <string> IDENT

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

couleur:
  | NOIR  { Noir }
  | ROUGE { Rouge }
  | BLEU  { Bleu }
  | VERT  { Vert }
  | JAUNE { Jaune }
  | h = HEXCODE { Hexcode h }

instruction :
  | BAISSER_PINCEAU {BaisserPinceau}
  | LEVER_PINCEAU {LeverPinceau}
  | AVANCER; e = expression { Avancer e }
  | TOURNER; e = expression { Tourner e }
  | COULEUR_PINCEAU; c = couleur { CouleurPinceau c }
  | LARGEUR_PINCEAU; e = expression { LargeurPinceau e }
  | VAR; i = IDENT { DeclVar i }
  | VAR; i = IDENT; EGAL; e = expression { DeclInitVar(i, e) }
  | i = IDENT; EGAL; e = expression { Affectation(i, e) }

// Expressions mathématiques :
expression :
  | n = NOMBRE { Nombre n }
  | i = IDENT { Variable i }
  | PAR_G; e = expression; PAR_D { e }
  | e1 = expression; PLUS; e2 = expression { Op(e1, Add, e2)}
  | e1 = expression; MOINS; e2 = expression { Op(e1, Sub, e2)} 
  | e1 = expression; MULT; e2 = expression { Op(e1, Mul, e2)} 
  | e1 = expression; DIV; e2 = expression { Op(e1, Div, e2)} 