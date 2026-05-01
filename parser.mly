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

%token SI ALORS SINON TANT_QUE FAIRE REPETER FOIS DEBUT FIN
%token VRAI FAUX
%token EQ NEQ LT LE GT GE AND OR NOT

%token ALEATOIRE

/* Priorités pour résoudre le conflit du if/else (Dangling else) */
%nonassoc ALORS
%nonassoc SINON

/* Priorités pour les booléens */
%left OR
%left AND
%nonassoc NOT

/* Priorités mathématiques*/
%left PLUS MOINS
%left MULT DIV
%nonassoc UMINUS /* Priorité maximale pour le moins unaire */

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

condition:
  | VRAI { Vrai }
  | FAUX { Faux }
  | NOT; c = condition { Non c }
  | c1 = condition; AND; c2 = condition { OpBool(c1, And, c2) }
  | c1 = condition; OR; c2 = condition { OpBool(c1, Or, c2) }
  | e1 = expression; EQ; e2 = expression { Comp(e1, Eq, e2) }
  | e1 = expression; NEQ; e2 = expression { Comp(e1, Neq, e2) }
  | e1 = expression; LT; e2 = expression { Comp(e1, Lt, e2) }
  | e1 = expression; LE; e2 = expression { Comp(e1, Le, e2) }
  | e1 = expression; GT; e2 = expression { Comp(e1, Gt, e2) }
  | e1 = expression; GE; e2 = expression { Comp(e1, Ge, e2) }
  | PAR_G; c = condition; PAR_D { c }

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
  // Boucles et conditions
  | SI; c = condition; ALORS; i = instruction %prec ALORS { Si(c, i) }
  | SI; c = condition; ALORS; i1 = instruction; SINON; i2 = instruction { SiSinon(c, i1, i2) }
  | TANT_QUE; c = condition; FAIRE; i = instruction { TantQue(c, i) }
  | REPETER; e = expression; FOIS; i = instruction { Repeter(e, i) }
  | DEBUT; b = bloc_instructions; FIN { Bloc b }

// Expressions mathématiques :
expression :
  | n = NOMBRE { Nombre n }
  | i = IDENT { Variable i }
  | PAR_G; e = expression; PAR_D { e }
  | e1 = expression; PLUS; e2 = expression { Op(e1, Add, e2)}
  | e1 = expression; MOINS; e2 = expression { Op(e1, Sub, e2)} 
  | e1 = expression; MULT; e2 = expression { Op(e1, Mul, e2)} 
  | e1 = expression; DIV; e2 = expression { Op(e1, Div, e2)} 
  | MOINS; e = expression %prec UMINUS { Neg e }
  | ALEATOIRE; e = expression %prec UMINUS { Aleatoire e }