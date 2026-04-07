open Ast
open Graphics

let () =
open_graph " 800x800";
set_window_title "Projet GAS";
set_line_width 5;
set_color black;
moveto 400 400
;;

let dessiner = ref false;;
let angle = ref 0.0;;

let rec evaluate = function
    | Nombre i −> i
    | Op(e1 , Add ,e2) -> (evaluate e1) + (evaluate e2)
    | Op(e1 , Sub ,e2) -> (evaluate e1) - (evaluate e2)
    | Op(e1 , Mul ,e2) -> (evaluate e1) * (evaluate e2)
    | Op(e1 , Div ,e2) -> if ((evaluate e2) <> 0) then (evaluate e1) / (evaluate e2) else failwith "Erreur : division par zéro !"
;;

let rec dessine (i : instruction list) =
    match i with
    | [] -> ()
    | BaisserPinceau::r -> dessiner := true; dessine r
    | LeverPinceau::r -> dessiner := false; dessine r
    | Avancer(e)::r ->
    let dx = int_of_float (float_of_int(evaluate e) *. cos (!angle *. Float.pi /. 180.)) in
    let dy = int_of_float (float_of_int(evaluate e) *. sin (!angle *. Float.pi /. 180.)) in
    let new_dx = dx + current_x() in
    let new_dy = dy + current_y() in
    if (new_dx < 0 || new_dx > 800 || new_dy < 0 || new_dy > 800) then failwith "Erreur : le curseur sort de la fenêtre graphique !"
    else (if (!dessiner) then rlineto dx dy else rmoveto dx dy; dessine r)
    | Tourner(e)::r -> angle := !angle +. float_of_int(evaluate e); dessine r
;;
