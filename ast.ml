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
  | Neg of expression          (* Pour le moins unaire, ex: -5 *)
  | Aleatoire of expression    (* Pour l'aléatoire, ex: Aleatoire 100 *)

(* Les conditions *)
type comparateur = Eq | Neq | Lt | Le | Gt | Ge
type op_bool = And | Or

type condition =
  | Vrai
  | Faux
  | Non of condition
  | OpBool of condition * op_bool * condition
  | Comp of expression * comparateur * expression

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
  | Si of condition * instruction
  | SiSinon of condition * instruction * instruction
  | TantQue of condition * instruction
  | Repeter of expression * instruction
  | Bloc of instruction list (* Pour gérer 'Debut ... Fin' *)

type programme = instruction list