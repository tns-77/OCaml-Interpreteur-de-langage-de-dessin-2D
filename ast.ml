type operateur = 
  | Add
  | Sub
  | Mul
  | Div

type expression = 
  | Nombre of int
  | Op of expression * operateur * expression

type instruction = 
  | BaisserPinceau
  | LeverPinceau
  | Avancer of expression
  | Tourner of expression

type programme = instruction list