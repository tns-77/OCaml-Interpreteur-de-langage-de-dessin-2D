{
  open Parser
  exception Lexing_error of string
}

let chiffre = ['0'-'9']
let nombre = '-'? chiffre+
let espace = [' ' '\t' '\r' '\n']

rule token = parse
  | espace+   {token lexbuf} (* On ignore les espaces *)
  | "BaisserPinceau" { BAISSER_PINCEAU }
  | "LeverPinceau" { LEVER_PINCEAU }
  | "Avancer" {AVANCER}
  | "Tourner" {TOURNER}
  | ";" {POINT_VIRGULE}
  | "+" {PLUS}
  | "-" {MOINS}
  | "*" {MULT}
  | "/" {DIV}
  | "(" {PAR_G}
  | ")" {PAR_D}
  | nombre as n {NOMBRE (int_of_string n)}
  | eof { EOF }
  | _ as c { raise (Lexing_error ("Caractère inattendu : " ^ String.make 1 c))}