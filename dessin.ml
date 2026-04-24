open Ast
open Graphics

(* État global du curseur *)
let dessiner = ref false
let angle = ref 90.0 (* Initialisé à 90° pour pointer vers le Nord [cite: 233] *)

let env = Hashtbl.create 17

(* Évaluation des expressions mathématiques [cite: 367-370] *)
let rec evaluate = function
    | Nombre i -> i
    | Variable s ->
        begin match Hashtbl.find_opt env s with
        | None -> failwith ("Erreur : la variable " ^ s ^ " n'a pas été déclarée !")
        | Some None -> failwith ("Erreur : la variable " ^ s ^ " n'a pas été intialisée !")
        | Some (Some v) -> v
    end
    | Op(e1, Add, e2) -> (evaluate e1) + (evaluate e2)
    | Op(e1, Sub, e2) -> (evaluate e1) - (evaluate e2)
    | Op(e1, Mul, e2) -> (evaluate e1) * (evaluate e2)
    | Op(e1, Div, e2) -> 
        let v2 = evaluate e2 in
        if v2 <> 0 then (evaluate e1) / v2 
        else failwith "Erreur d'exécution : division par zéro !"

let color_of_ast = function
    | Ast.Noir -> Graphics.black
    | Ast.Rouge -> Graphics.red
    | Ast.Bleu -> Graphics.blue
    | Ast.Vert -> Graphics.green
    | Ast.Jaune -> Graphics.yellow
    | Ast.Hexcode(s) -> int_of_string("0x" ^ s)

(* Interpréteur de l'AST : transforme les instructions en commandes Graphics [cite: 371-376] *)
let rec dessine (instructions : instruction list) =
    match instructions with
    | [] -> ()
    | BaisserPinceau :: reste -> 
        dessiner := true; 
        dessine reste
    | LeverPinceau :: reste -> 
        dessiner := false; 
        dessine reste
    | Avancer(e) :: reste ->
        let d = float_of_int (evaluate e) in
        (* Calcul du déplacement relatif en x et y via trigonométrie *)
        let dx = int_of_float (d *. cos (!angle *. Float.pi /. 180.)) in
        let dy = int_of_float (d *. sin (!angle *. Float.pi /. 180.)) in
        
        (* Vérification de sortie du canevas [cite: 262] *)
        let new_x = current_x () + dx in
        let new_y = current_y () + dy in
        if new_x < 0 || new_x > 800 || new_y < 0 || new_y > 800 then
            failwith "Erreur d'exécution : le curseur sort de la fenêtre !"
        else
            (if !dessiner then rlineto dx dy else rmoveto dx dy;
            dessine reste)
    | Tourner(e) :: reste -> 
        angle := !angle +. float_of_int (evaluate e); 
        dessine reste
    | CouleurPinceau(c) :: reste ->
        let color = color_of_ast c in
        set_color color;
        dessine reste
    | LargeurPinceau(w) :: reste ->
        let width = evaluate w in
        if width < 1 then
            failwith "Erreur : la largeur du pinceau est trop petite !"
        else
            (set_line_width width;
            dessine reste)
    | DeclVar(id) :: reste ->
        if Hashtbl.mem env id then
            failwith ("Erreur : la variable " ^ id ^ " a déjà été déclarée !")
        else
            (Hashtbl.add env id None;
            dessine reste)
    | DeclInitVar(id, e) :: reste ->
        if Hashtbl.mem env id then
            failwith ("Erreur : la variable " ^ id ^ " a déjà été déclarée !")
        else
            let v = evaluate e in
            (Hashtbl.add env id (Some v);
            dessine reste)
    | Affectation(id, e) :: reste ->
        if not(Hashtbl.mem env id) then
            failwith ("Erreur : la variable " ^ id ^ " n'a pas été déclarée !")
        else
            let v = evaluate e in
            (Hashtbl.replace env id (Some v);
            dessine reste)

(* Fonction principale : lie le Lexer, le Parser et le Dessin  *)
let interpreter filename =
    let ic = open_in filename in
    let lexbuf = Lexing.from_channel ic in
    try
        (* 1. Analyse syntaxique pour construire l'AST *)
        let programme = Parser.main Lexer.token lexbuf in
        
        (* 2. Initialisation de la fenêtre graphique [cite: 233] *)
        open_graph " 800x800";
        set_window_title "Projet GAS - Phase 1";
        set_line_width 1;
        set_color black;
        moveto 400 400; (* Placé au centre *)
        
        (* 3. Lancement de l'interpréteur *)
        dessine programme;
        
        (* 4. Finalisation *)
        ignore (read_key ());
        close_graph ();
        close_in ic
    with
    | Lexer.Lexing_error msg ->
        Printf.fprintf stderr "Erreur lexicale : %s\n" msg;
        exit 1
    | Parser.Error ->
        let pos = Lexing.lexeme_start_p lexbuf in
        Printf.fprintf stderr "Erreur de syntaxe à la ligne %d\n" pos.pos_lnum;
        exit 1
    | Failure msg ->
        Printf.fprintf stderr "%s\n" msg;
        exit 1

(* Point d'entrée du programme (CLI) *)
let () =
    if Array.length Sys.argv < 2 then
        print_endline "Usage: dune exec ./dessin.exe <votre_fichier.txt>"
    else
        interpreter Sys.argv.(1)