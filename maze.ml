open Grid

let display_help_message () =
  Printf.printf "                              Labyrinthes \n\n";
  (*Lecture et affichage d'un fichier*)
  Printf.printf "./maze.exe print fichier : fichier est de format .laby. \nLit et affiche le fichier. \n\n";
  (*Résolution d'un labyrinthe*)
  Printf.printf "./maze.exe solve fichier : fichier est de format .laby. \nRésout le labyrinthe contenu dans le fichier. \n\n";
  (*Génération aléatoire d'un labyrinthe*)
  Printf.printf "./maze.exe random n m : n est la hauteur et m la largeur du labyrinthe. \nGénère un labyrinthe aléatoire avec les propriétés demandées. \n\n"
;;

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
;;

let read_and_print fichier =
  Printf.printf "Affichage du labyrinthe :\n";
  dump_file (open_in fichier)
;;

let solve fichier =
  Printf.printf "Résolution à faire !\n"
;;

let random_generation n m =
  generate_laby n m
;;

let test fichier =
  (* Tester si l'affichage read_and_print fichier est bien le même que dans le fichier *)
  (* Tester si l'affichage ([print]) d'une structure grid est bien le même que le fichier qu'on a converti en labyrinthe ([from_file]) *)

  (*
  Printf.printf "On convertit le fichier en labyrinthe.\n";
  let laby = from_file fichier in
  Printf.printf "Fichier convertit !\n";
  Printf.printf "On affiche le labyrinthe : \n";
  print laby;
  Printf.printf "\n";
  *)

  (*let g0 = init_full_grid 4 5 in
  Printf.printf "On affiche une grille pleine : \n";
  print g0;*)

  (*let g1 = init_grid 6 6 in
  Printf.printf "On affiche une grille vide : \n";
  print g1;*)

  let g2 = generate_laby 3 2 in
  Printf.printf "On affiche un laby aléa : \n";
  print g2;

  (*let g3 = from_file "test/maze_3x2.laby" in
  Printf.printf "On solve : \n";
  print g3;*)
  (*Printf.printf "E is here : (%d, %d) \n" (fst (solve_laby g3)) (snd (solve_laby g3));*)
;;

match Array.to_list Sys.argv with
| [ _; "--help" ] -> display_help_message ()
| [ _; "print"; fichier ] -> if not (Sys.file_exists fichier) then Printf.printf "Le fichier '%s' n'existe pas. \n" fichier
                             else read_and_print fichier
| [ _; "solve"; fichier ] -> if not (Sys.file_exists fichier) then Printf.printf "Le fichier '%s' n'existe pas. \n" fichier
                             else solve fichier
| [ _; "random"; n; m ] -> Printf.printf "random_generation" (*print (random_generation n m)*) (* pourquoi m et n sont des string ? *)
| [ _; "test"; fichier] -> if not (Sys.file_exists fichier) then Printf.printf "Le fichier '%s' n'existe pas. \n" fichier
                           else test fichier
| _ -> failwith "Ligne de commande invalide : essayez avec --help."