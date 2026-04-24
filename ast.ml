type couleur =
  | Noir
  | Rouge
  | Bleu
  | Vert
  | Jaune
  | Hexcode of string


type operateur = 
  | Add
  | Sub
  | Mul
  | Div

type expression = 
  | Nombre of int
  | Op of expression * operateur * expression
  | Variable of string

type instruction = 
  | BaisserPinceau
  | LeverPinceau
  | Avancer of expression
  | Tourner of expression
  | CouleurPinceau of couleur
  | LargeurPinceau of expression
  | DeclVar of string                     (* Var id *)
  | DeclInitVar of string * expression    (* Var id = expression *)
  | Affectation of string * expression    (* id = expression *)

type programme = instruction list