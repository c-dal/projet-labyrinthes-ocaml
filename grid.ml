type case = {
  coord : (int * int); (* de (0 0) à (n-1 m-1) (numero de ligne, numero de colonne) *)
  char : string;
  walls : bool list;
}

type grid = (case array) array

let init_case g i j =
  if i < 0 || j < 0 || i >= Array.length g || j >= Array.length g.(0) then failwith "Coordonnées invalides"
  else {coord = (i, j); char = "N"; walls = [false; false; false; false]}

let set_case g cd =
  let i, j = cd in 
  if i < 0 || j < 0 || i >= Array.length g || j >= Array.length g.(0) then failwith "Coordonnées invalides"
  (* il faut penser à changer les coordonnees de la case si elles sont a (-1,-1) *)
  else {coord = cd; char = ch; walls = w}

let set_char g cd ch =
  (* On ne peut pas faire set_char si la case n'a pas déjà des coordonnées valides dans la grille : il faut déjà avoir fait un set_case *)
  let i, j = cd in
  let c = g.(i).(j) in
  if c.coord != cd then failwith "Coordonées invalides"
  else {coord = cd; char = ch; walls = c.walls}

let add_wall g cd m =
  (* Les seuls valeurs possibles pour m sont 'h', 'd', 'b', 'g', ce qui permet d'identifier le mur à ajouter. Si un autre caractère est pris en paramètre, aucun mur ne change *)
  let i, j = cd in
  let c = g.(i).(j) in
  if c.coord != cd then failwith "Coordonées invalides"
  else begin
    match m with
      | "h" -> {coord = cd; char = ch; walls = [true; c.walls.(1); c.walls.(2); c.walls.(3)]
      | "d" -> {coord = cd; char = ch; walls = [c.walls.(0); true; c.walls.(2); c.walls.(3)]
      | "b" -> {coord = cd; char = ch; walls = [c.walls.(0); c.walls.(1); true; c.walls.(3)]
      | "g" -> {coord = cd; char = ch; walls = [c.walls.(0); c.walls.(1); c.walls.(2); true]
      | _ -> {coord = cd; char = ch; walls = [c.walls.(0); c.walls.(1); c.walls.(2); c.walls.(3)]
    
let del_wall g cd m =
  (* Les seuls valeurs possibles pour m sont 'h', 'd', 'b', 'g', ce qui permet d'identifier le mur à retirer. Si un autre caractère est pris en paramètre, aucun mur ne change *)
  let i, j = cd in
  let c = g.(i).(j) in
  if c.coord != cd then failwith "Coordonées invalides"
  else begin
    match m with
      | "h" -> {coord = cd; char = ch; walls = [false; c.walls.(1); c.walls.(2); c.walls.(3)]
      | "d" -> {coord = cd; char = ch; walls = [c.walls.(0); false; c.walls.(2); c.walls.(3)]
      | "b" -> {coord = cd; char = ch; walls = [c.walls.(0); c.walls.(1); false; c.walls.(3)]
      | "g" -> {coord = cd; char = ch; walls = [c.walls.(0); c.walls.(1); c.walls.(2); false]
      | _ -> {coord = cd; char = ch; walls = [c.walls.(0); c.walls.(1); c.walls.(2); c.walls.(3)]

let init_grid n m =
  let g = Array.make_matrix n m {coord = (-1, -1); char = "N"; walls = [false; false; false; false]} in
  let rec loop_line i = 
    if i < n then begin
      let rec loop_col j =
        if j < m then begin
          g.(i).(j) <- init_case g i j;
          loop_col (j+1)
        end
      in loop_col 0
    end
  in loop_line 0;
  (*creer une fonction de test a appeler. si tout va bien on renvoie g, sinon une erreur*)
  g

let from_file f =
  (* Idée générale :
  On parcours chaque ligne du fichier. 
  - Lorsqu'on rencontre un mur horizontal (-), on considère que c'est le mur du haut de la case sur laquelle on travaille.
    Cette case doit être modifiée (coordonnées valides et murs updatés) dans le tableau correspondant à la ligne courante.
    On doit également modifier la case au dessus de la case sur laquelle on travaille (si on est sur la 2eme ou plus ligne du laby) pour lui ajouter un mur du bas.
    Si ce mur est sur la dernière ligne du fichier, il ne faut pas créer une nouvelle case mais modifier la dernière ligne du tableau de tableaux pour ajouter les murs du bas.
    ??? Initialiser directement la grille avec les contours ? Donc pas besoin de parcourir la dernière ligne du fichier, à part pour vérifier qu'il est valide. ???
  - Lorsqu'on rencontre un mur vertical (|), on considère que c'est le mur de gauche de la case sur laquelle on travaille.
    On doit donc modifier la liste des murs de cette case pour lui ajouter un mur de gauche, et modifier la liste des murs de la case à gauche (si on est sur la 2eme 
    ou plus colonne du laby) pour lui ajouter un mur droit. 
    Si ce mur est le dernier élément de la ligne, il faut seulement ajouter un mur droit à la dernière case de la ligne.
  - Lorsqu'on rencontre un " " ou un + on rappelle la boucle sur le caractère suivant.
  - Lorsqu'on rencontre un E ou un S on modifie seulement l'élément char de la case courante.
  *)
  let in_c = open_in f in
  let g = init_grid 1 1 in
  (* Récursion sur les lignes du fichier (in_c), i et j ne changent pas à chaque ligne/colonne du fichier *)
  let rec loop_line in_c i j =
    try
      match input_line in_c with
      | e -> 
        let s = input_line in_c in
        let ls = String.length s in
        let a = Array.make ((ls-1)/2) {coord = (-1, -1); char = "N"; walls = [false; false; false; false]} in
        (* On crée un tableau qui représente une ligne de la grille (!= 1 ligne du fichier) qui contient le bon nombre de cases mais initialisées correctement *)
        (* Récursion sur les caractères de la ligne du fichier repérsentée par s. On accède à chaque caractère avec l'indice k. *)
        let rec loop_char k =
          if k < ls then begin
            match s.[k] with
            | '+' -> loop_char (k+1)
            | '|' -> 
              if k = ls-1 then
                (* Penser à créer une/des fonction.s qui modifie.nt une case à partir des éléments qu'on lui/leur donne *)
                Array.set a j {coord = (i, j); char = "N"; walls = [false; true; false; false]}
              else
                Array.set a j {coord = (i, j); char = "N"; walls = [false; false; false; true]} 
            | '-' -> g
            | 'E' -> g (* !!! ATTENTION !!! On ne peut pas faire un set, car on risquerait d'écraser les infos de la case courante (ex : les murs) *)
            | 'S' -> g (* IDEM. On va pouvoir utiliser les fonctions mentionnées au-dessus, qui devront prendre en paramètre les coordonnées et une grille *)
            | ' ' -> loop_char (k+1)
            | _ -> g (*erreur*)
          end
        in loop_char 0
    with
      | End_of_file -> 
          close_in in_c;
          g
  in loop_line in_c 0 0

(*
let dump_file in_c =
  let rec loop in_c =
    try
      match input_line in_c with
      | e -> 
        Printf.printf "%s\n" e;
        loop in_c
    with
      | End_of_file -> 
        Printf.printf "\n";
        close_in in_c
  in loop in_c    
*)
let print =
  Printf.printf "a faire"
