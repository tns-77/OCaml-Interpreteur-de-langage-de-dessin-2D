type couleur =
  | Noir
  | Rouge
  | Bleu
  | Vert
  | Jaune
  | Hex of string


type operateur = 
  | Add
  | Sub
  | Mul
  | Div

type expression = 
  | Nombre of int
  | Op of expression * operateur * expression

type couleur =
  | Noir
  | Rouge
  | Bleu
  | Vert
  | Jaune
  | Hexcode of string

type instruction = 
  | BaisserPinceau
  | LeverPinceau
  | Avancer of expression
  | Tourner of expression
  | CouleurPinceau of couleur
  | LargeurPinceau of expression

type programme = instruction list