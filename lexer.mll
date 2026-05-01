{
  open Parser
  exception Lexing_error of string
}

let chiffre = ['0'-'9']
let nombre = '-'? chiffre+
let espace = [' ' '\t' '\r' '\n']
let hexchar = ['0'-'9' 'a'-'f' 'A'-'F']
let hexcode = hexchar+

let id = ['a'-'z' 'A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9']*

rule token = parse
  | espace+   {token lexbuf} (* On ignore les espaces *)
  | "BaisserPinceau" | "Baisser Pinceau" { BAISSER_PINCEAU }
  | "LeverPinceau" |"Lever Pinceau" { LEVER_PINCEAU }
  | "Avancer" {AVANCER}
  | "Tourner" {TOURNER}
  | "CouleurPinceau" | "Couleur Pinceau" { COULEUR_PINCEAU }
  | "Largeur Pinceau" | "LargeurPinceau" { LARGEUR_PINCEAU }
  | "noir"           { NOIR }
  | "rouge"          { ROUGE }
  | "bleu"           { BLEU }
  | "vert"           { VERT }
  | "jaune"          { JAUNE }
  | hexcode as h     { HEXCODE h }
  | "Var"            { VAR }
  | "Si"             { SI }
  | "Alors"          { ALORS }
  | "Sinon"          { SINON }
  | "Tant que"       { TANT_QUE }
  | "Faire"          { FAIRE }
  | "Repeter"        { REPETER }
  | "Fois"           { FOIS }
  | "Debut"          { DEBUT }
  | "Fin"            { FIN }
  | "vrai"           { VRAI }
  | "faux"           { FAUX }
  | "=="             { EQ }
  | "!="             { NEQ }
  | "<="             { LE }
  | ">="             { GE }
  | "<"              { LT }
  | ">"              { GT }
  | "&&"             { AND }
  | "||"             { OR }
  | "!"              { NOT }
  | "Aleatoire"      { ALEATOIRE }
  | id as nom        { IDENT nom }
  | "="              { EGAL }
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