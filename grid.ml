type case = {
  coord : (int * int); (* de (0 0) à (n-1 m-1) (numero de ligne, numero de colonne) *)
  chara : string;
  walls : bool array;
}

type grid = (case array) array

let set_case g cd =
  let i, j = cd in 
  if i < 0 || j < 0 || i >= Array.length g || j >= Array.length g.(0) then failwith "Coordonnees invalides (set_case)."
  else begin
    let c = g.(i).(j) in
    {coord = cd; chara = c.chara; walls = c.walls}
  end
;;

let set_char g cd ch =
  let i, j = cd in
  let c = g.(i).(j) in
  let c1, c2 = c.coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (set_char)."
  else begin
    match ch with
	  | "s" | "S" -> {coord = cd; chara = "S"; walls = c.walls}
	  | "e" | "E" -> {coord = cd; chara = "E"; walls = c.walls}
	  | "n" | "N" -> {coord = cd; chara = "N"; walls = c.walls}
	  | "v" | "V" -> {coord = cd; chara = "V"; walls = c.walls}
	  | _ -> c
  end
;;

let add_wall g cd w =
  let i, j = cd in
  if i < 0 || j < 0 then failwith "Coordonnees negatives invalides (add_wall)."
  else begin
    let c = g.(i).(j) in
    let c1, c2 = c.coord in
    Printf.printf "cd = (%d, %d) != (%d, %d)\n" i j c1 c2;
    if c1 != i || c2 != j then failwith "Coordonnees invalides (add_wall)."
    else begin
      match w with
        | "h" -> 
          Array.set c.walls 0 true;       
          c
        | "d" -> 
          Array.set c.walls 1 true;  
          c
        | "b" -> 
          Array.set c.walls 2 true; 
          c
        | "g" -> 
          Array.set c.walls 3 true; 
          c
        | "" -> c
        | _ -> c
    end
  end
;;

let del_wall g cd m =
  (* Les seuls valeurs possibles pour m sont 'h', 'd', 'b', 'g', ce qui permet d'identifier le mur à retirer. Si un autre caractère est pris en paramètre, aucun mur ne change. *)
  let i, j = cd in
  let c = g.(i).(j) in
  let c1, c2 = c.coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (del_wall)."
  else begin
    match m with
      | "h" -> 
        Array.set c.walls 0 false;       
        c
      | "d" -> 
        Array.set c.walls 1 false;       
        c
      | "b" -> 
        Array.set c.walls 2 false;       
        c
      | "g" -> 
        Array.set c.walls 3 false;       
        c
      | "" -> c
      | _ -> c
  end
;;

let is_End g cd =
  let i, j = cd in
  let c1, c2 = g.(i).(j).coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (is_End)."
  else g.(i).(j).chara = "E"
;;

let find_Start g =
  let n = Array.length g in
  let m = Array.length g.(0) in
  let s = Array.make 2 (-1) in
  let rec loop_line i =
    let rec loop_col j =
      if j < m then begin
        if g.(i).(j).chara = "S" then begin
          Array.set s 0 i;
          Array.set s 1 j 
        end
        else loop_col (j+1)
      end
    in loop_col 0;
    if i < n then loop_line (i+1)
  in loop_line 0;
  if s.(0) = -1 && s.(1) = -1 then failwith "Labyrinthe invalide : pas de start (find_Start)."
  else (s.(0), s.(1))
;;

let caseH g cd =
  let i, j = cd in
  let c1, c2 = g.(i).(j).coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (caseH).";
  if i = 0 then (-1, -1)
  else (i-1, j)
;;

let caseD g cd =
  let i, j = cd in
  let c1, c2 = g.(i).(j).coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (caseD).";
  if j = Array.length g.(0) then (-1, -1)
  else (i, j+1)
;;

let caseB g cd =
  let i, j = cd in
  let c1, c2 = g.(i).(j).coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (caseB).";
  if i = Array.length g then (-1, -1)
  else (i+1, j)
;;

let caseG g cd =
  let i, j = cd in
  let c1, c2 = g.(i).(j).coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (caseG).";
  if j = 0 then (-1, -1)
  else (i, j-1)
;;

let neighbours g cd = 
  (* Renvoie un array de la forme [H, B, G, D]. *)
  let n = Array.make 4 (-1, -1) in
  Array.set n 0 (caseH g cd);
  Array.set n 1 (caseD g cd);
  Array.set n 2 (caseB g cd);
  Array.set n 3 (caseG g cd);
  n
;;

let cases_possibles g cd =
  let i, j = cd in
  let c1, c2 = g.(i).(j).coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (cases_possibles).";
  let p = Array.make 4 (-1, -1) in
  let n = neighbours g cd in
  if n.(0) != (-1, -1) then
    if g.(i).(j).walls.(0) = false then Array.set p 0 ((fst n.(0))-1, snd n.(0));
  if n.(1) != (-1, -1) then 
    if g.(i).(j).walls.(1) = false then Array.set p 1 ((fst n.(0)), snd n.(0)+1);
  if n.(2) != (-1, -1) then
    if g.(i).(j).walls.(2) = false then Array.set p 2 ((fst n.(0))+1, snd n.(0));
  if n.(3) != (-1, -1) then 
    if g.(i).(j).walls.(3) = false then Array.set p 3 ((fst n.(0)), snd n.(0)-1);
  p
;;

let visited g cd =
  let i, j = cd in
  let c = g.(i).(j) in
  let c1, c2 = c.coord in
  if c1 != i || c2 != j || i < 0 || j < 0 then failwith "Coordonnees invalides (is_End)."
  else g.(i).(j).chara = "V"
;;

let init_grid n m =
  let w = Array.make 4 false in
  let g = Array.make_matrix n m {coord = (-1, -1); chara = "N"; walls = w} in
  let rec loop_line i = 
    if i < n then begin
      let rec loop_col j =
        if j < m then begin
          g.(i).(j) <- set_case g (i, j);
          loop_col (j+1)
        end
      in loop_col 0;
      loop_line (i+1)
    end
  in loop_line 0;
  (*!!!!!!!!! creer une fonction de test a appeler. si tout va bien on renvoie g, sinon une erreur !!!!!!!!*)
  g
;;

let init_full_grid n m =
  let w = Array.make 4 true in
  let g = Array.make_matrix n m {coord = (-1, -1); chara = "N"; walls = w} in
  let rec loop_line i = 
    if i < n then begin
      let rec loop_col j =
        if j < m then begin
          g.(i).(j) <- set_case g (i, j);
          loop_col (j+1)
        end
      in loop_col 0
    end
  in loop_line 0;
g
;;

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

  (* Création d'une grille de la bonne dimension *)
  let in_c = open_in f in
  (* Nombre de caractères dans le fichier *)
  let nb_char = In_channel.length in_c in 
  let line0 = input_line in_c in 
  (* Nombre de caractères dans une ligne *)
  let len_line0 = String.length line0 in 
  (* Nombre de lignes dans le fichier (on retire 1 car il y a une dernière ligne vide dans tous les fichiers). *)
  let nb_line = ((Int64.to_int nb_char)/len_line0)-1 in 

  Printf.printf "Il y a %d lignes dans le fichier, %d caracteres dans la 1ere ligne \n" nb_line len_line0;
  Printf.printf "Il y a %d cases : %d lignes et %d colonnes\n" (((nb_line-1)/2)*((len_line0-1)/2)) ((nb_line-1)/2) ((len_line0-1)/2);

  Printf.printf "Creation de la grille.\n";
  let g = init_grid ((nb_line-1)/2) ((len_line0-1)/2) in

  (* Récursion sur les lignes du fichier (in_c), i est incrémenté dans l'appel récursif. *)
  Printf.printf "Recursion sur les lignes du fichier.\n";
  let rec loop_line in_c i =

    (* Si c'est la première ligne du fichier : cas particulier, toute la bordue doit être pleine, 
       donc on doit alterner les '+' et les '-'. *)
    if i = 0 then begin
      Printf.printf "ligne%d = %s \n" i line0;
      let a = g.(0) in
      Printf.printf "a cree\n";
      let rec loop1 k =
        Printf.printf "k = %d\n" k;
        if k < len_line0 then begin
          Printf.printf "line0.[k] = %c\n" line0.[k];
          match line0.[k] with
          | e -> (* C'est la première ligne du fichier, elle n'est valide
                    que si les caractères sont + ou - exclusivement.
                    On vérifie donc en fonction de la parité de k si c'est
                    le bon caractère, sinon le fichier est invalide. *)

                if (k mod 2 = 0 && e != '+') || (k mod 2 = 1 && e != '-') then 
                  failwith "Fichier invalide : bordure du haut mal dessinee. (from_file)"
                else if k mod 2 = 1 then begin
                  Printf.printf "avant add_wall : ((k+1)/2) = %d \n" ((k+1)/2);
                  let c = add_wall g (i, k/2) "h" in
                  Printf.printf "le mur a ete ajoute\n";
                  Array.set g.(i) (k/2) c;
                  Printf.printf "a a ete modifie\n";
                  loop1 (k+1)
                end
                else loop1 (k+1) 
        end
        else Array.set g 0 a
      in loop1 0 
    end (* Fin du if i = 0 *)

    else if i = nb_line-1 then begin
      let line = input_line in_c in
      Printf.printf "ligne%d = %s \n" i line;
      Printf.printf "(nb_line-2)/2 = %d \n" ((nb_line-2)/2);
      let ind = (nb_line-2)/2 in
      let a = g.(ind) in
      Printf.printf "a cree\n";
      let rec loop1 k =
        Printf.printf "k = %d\n" k;
        if k < len_line0-1 then begin
          Printf.printf "line.[k] = %c\n" line.[k];
          match line.[k] with
          | e -> (* C'est la première ligne du fichier, elle n'est valide
                    que si les caractères sont + ou - exclusivement.
                    On vérifie donc en fonction de la parité de k si c'est
                    le bon caractère, sinon le fichier est invalide. *)

                if (k mod 2 = 0 && e != '+') || (k mod 2 = 1 && e != '-') then 
                  failwith "Fichier invalide : bordure du haut mal dessinee. (from_file)"
                else if k mod 2 = 1 then begin
                  Printf.printf "avant add_wall : (ind) = %d, ((k-1)/2) = %d \n" (ind) ((k-1)/2);
                  let c = add_wall g (ind, (k-1)/2) "h" in
                  Printf.printf "le mur a ete ajoute\n";
                  Array.set g.(ind) ((k-1)/2) c;
                  Printf.printf "a a ete modifie\n";
                  loop1 (k+1)
                end
                else loop1 (k+1) 
        end 
      else if k = len_line0-1 then begin
        loop1 (k+1)
      end
      in loop1 0
    end (* Fin du else if i = nb_line-1 *)

    (* On met la ligne courante dans line et on parcourt chaque caractère de la ligne du fichier *)
    else if i < nb_line-1 then begin
      let line = input_line in_c in
      Printf.printf "i = %d \nligne %d : %s \n" i i line;

      match line with
      | e -> 
        if String.length line != len_line0 then failwith "Fichier invalide : lignes de longueurs differentes. (from_file)"
        else begin
          (* On enregistre la ligne courante de la grille g pour pouvoir la modifier et la réinsérer dans g à la fin. *)
          let indice_l = (i - (i mod 2))/2 in
          let a = g.(indice_l) in
          
          (* Récursion sur les caractères de la ligne du fichier repérsentée par line. On accède à chaque caractère avec l'indice k. *)
          let rec loop_char k =
            Printf.printf "i = %d, k = %d\n" i k;
            Printf.printf "i = %d \nligne %d : %s \n" i i line;

            if k < len_line0-1 then begin
              let car = line.[k] in
              if k = 0 then begin
                Printf.printf "coucou, k=0\n";
                if (i mod 2 = 0 && car != '+') || (i mod 2 = 1 && car != '|') then
                  failwith "Fichier invalide : bordure de gauche mal dessinee. (from_file)"
                else begin
                  if i mod 2 = 1 then begin
                    Printf.printf "indice_l = %d \n" indice_l ;
                    (* add_wall renvoie coordonnées invalides, à vérifier *)
                    let c = add_wall g (indice_l, 0) "g" in
                    Array.set g.(indice_l) 0 c;
                    loop_char (k+1)
                  end
                end
              end (* Fin du if k = 0 *)

              else begin
                Printf.printf "car courant : %c, car suivant : %c . \n" car line.[k+1];
                let indice_c = (k - (k mod 2))/2 in
                match car with
                | '+' -> Printf.printf "coucou c'est un + \n";
                  if k mod 2 = 1 then failwith "Fichier invalide : coin mal place. (from_file)"
                  else loop_char (k+1)

                | '|' -> Printf.printf "coucou c'est un | \n";
                  if k mod 2 = 1 then failwith "Fichier invalide : mur vertical mal place. (from_file)"
                  else begin
                    let c_droite = add_wall g (indice_l, indice_c) "g" in
                    let c_gauche = add_wall g ((i-1)/2, indice_c-1) "d" in
                    Array.set a (indice_c) c_droite;
                    Array.set a (indice_c-1) c_gauche;
                    loop_char (k+1)
                  end

                | '-' -> Printf.printf "coucou c'est un - \n";
                  if k mod 2 = 0 then failwith "Fichier invalide : mur horizontal mal place. (from_file)"
                  else if i = nb_line-1 then begin
                    let c = add_wall g (indice_l-1, indice_c) "b" in
                    Array.set g.(indice_l-1) (indice_c) c;
                    loop_char (k+1)
                  end
                  else begin
                    let c = add_wall g (indice_l, indice_c) "h" in
                    Array.set g.(indice_l) indice_c c;
                    loop_char (k+1)
                  end

                | 'E' -> Printf.printf "coucou c'est un E \n";
                  let c = set_char g (indice_l, indice_c) "E" in
                  Array.set a (indice_c) c;
                  loop_char (k+1)

                | 'S' -> Printf.printf "coucou c'est un S \n";
                  let c = set_char g (indice_l, indice_c) "S" in
                  Array.set a (indice_c) c;
                  loop_char (k+1)

                | ' ' -> Printf.printf "coucou c'est vide \n";
                  let c = set_char g (indice_l, indice_c) "N" in
                  Array.set a (indice_c) c;
                  loop_char (k+1)

                | _ -> failwith "Fichier invalide : caractere inconnu. (from_file)" 
      (* Fonction fichier invalide : une bordure tout autour. Verif longueur 1ere ligne. *)
              end (* Fin du else (if k = 0) *)
            end (* Fin de k < len_line0-1 *)

          in loop_char 0;
          Array.set g indice_l a; (* On réinsère la ligne i dans g. *)
          loop_line in_c (i+1)
        end (* Fin du else (if String.length line != len_line1) *)
    end (* Fin du else if i < nb_line-1 *)
    else close_in in_c;
    loop_line in_c (i+1)

  in loop_line in_c 0;
  g
;;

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
;;
*)

let print g =
  let n = Array.length g in
  let m = Array.length g.(0) in
  Printf.printf "Il y a %d lignes, %d colonnes\n" n m;
  let rec loop_line i =
    let rec loop_col j k =

      if k = 1 then begin
        if j = 0 then begin
          match g.(i).(j).walls.(0) with
          | true -> Printf.printf "+-+";
                    loop_col (j+1) 1
          | false -> Printf.printf "+ +";
                     loop_col (j+1) 1
        end
        else if j = m-1 then begin
          match g.(i).(j).walls.(0) with
          | true -> Printf.printf "-+";
                    Printf.printf "\n";
                    loop_col 0 2
          | false -> Printf.printf " +";
                     Printf.printf "\n";
                     loop_col 0 2
        end
        else begin
          match g.(i).(j).walls.(0) with
            | true -> Printf.printf "-+";
                      loop_col (j+1) 1
            | false -> Printf.printf " +";
                       loop_col (j+1) 1
        end
      end (* Fin du if k = 1 *)

      else if k = 2 then begin
        if j = m-1 && i = n-1 then loop_col 0 3
        else if j = m-1 then begin
          match g.(i).(j).chara with
          | "E" -> Printf.printf "E"
          | "S" -> Printf.printf "S"
          | " " | "V" | _ -> Printf.printf " ";
          match g.(i).(j).walls.(3) with
          | true -> Printf.printf "|\n";
          | false -> Printf.printf " \n";
        end
        else if j < m-1 then begin
          if j = 0 then Printf.printf "|";
          match g.(i).(j).chara with
          | "E" -> Printf.printf "E"
          | "S" -> Printf.printf "S"
          | " " | "V" | _ -> Printf.printf " ";
          match g.(i).(j).walls.(3) with
          | true -> Printf.printf "|";
                    loop_col (j+1) 2
          | false -> Printf.printf " ";
                     loop_col (j+1) 2
        end
      end (* Fin du else if k = 2 *)

      else if k = 3 then begin
        if j = 0 then begin
          match g.(i).(j).walls.(2) with
          | true -> Printf.printf "+-+"
          | false -> Printf.printf "+ +";
          loop_col (j+1) 3
        end
        else if j = n-1 then begin
          match g.(i).(j).walls.(2) with
          | true -> Printf.printf "-+"
          | false -> Printf.printf " +";
          Printf.printf "\n"
        end
        else begin
          match g.(i).(j).walls.(2) with
          | true -> Printf.printf "-+"
          | false -> Printf.printf " +";
          loop_col (j+1) 3
        end
      end (* Fin du else if k = 3 *)
    
    in loop_col 0 1;
    if i < n-1 then loop_line (i+1)
  in loop_line 0
;;

let solve_laby g =
  let s = find_Start g in
  let case_s = set_char g s "N" in
  Array.set g.(fst s) (snd s) case_s;
  let e = Array.make 2 (-1) in

  let rec loop_chemin i j =

    if g.(i).(j).chara = "E" then begin
      Array.set e 0 i;
      Array.set e 1 j;
    end

    (* else if g.(i).(j).chara = "V" then *)

    else if not(visited g (i, j)) then begin
      let case_courante = set_char g (i, j) "V" in
      Array.set g.(i) (j) case_courante;
      let p = cases_possibles g (i, j) in

      let rec loop_cases_possibles c =
        if c < 4 then begin
          if p.(c) = (-1, -1) then loop_cases_possibles (c+1)
          else begin
            loop_chemin (fst p.(c)) (snd p.(c));
            loop_cases_possibles (c+1)
          end
        end
      in loop_cases_possibles 0

    end
  
  in loop_chemin (fst s) (snd s);
  
  if e.(0) = -1 && e.(1) = -1 then failwith "Labyrinthe invalide : pas de end (solve_laby)."
  else (e.(0), e.(1))
;;

let generate_laby n m =
  let g = init_full_grid n m in

  let rec loop_create_laby i j =
    if i > 0 && i < n && j > 0 && j < m then begin

      if not(visited g (i, j)) then begin
        let case_courante = set_char g (i, j) "V" in
        Array.set g.(i) (j) case_courante;
        let n = neighbours g (i, j) in

        let rec loop_neighbours c =
          if c < 4 then begin
            if n.(c) = (-1, -1) then loop_neighbours (Random.int 4)
            else begin
              match c with
              | 0 -> 
                if g.(fst n.(c)).(snd n.(c)).walls.(0) = true then begin
                  let del = del_wall g (i, j) "h" in
                  Array.set g.(i) j del
                end
              | 1 -> 
                if g.(fst n.(c)).(snd n.(c)).walls.(1) = true then begin
                  let del = del_wall g (i, j) "b" in
                  Array.set g.(i) j del
                end
              | 2 -> 
                if g.(fst n.(c)).(snd n.(c)).walls.(2) = true then begin
                  let del = del_wall g (i, j) "g" in
                  Array.set g.(i) j del
                end
              | 3 -> 
                if g.(fst n.(c)).(snd n.(c)).walls.(3) = true then begin
                  let del = del_wall g (i, j) "d" in
                  Array.set g.(i) j del
                end
              | _ -> loop_neighbours (Random.int 4);
              loop_create_laby (fst n.(c)) (snd n.(c))
            end
          end
        in loop_neighbours (Random.int 4)

      end
    
    end
  in loop_create_laby 0 0;

  let n_randS = Random.int n in
  let m_randS = Random.int m in
  let case_start = set_char g (n_randS, m_randS) "S" in
  Array.set g.(n_randS) (m_randS) case_start;
  let n_randE = Random.int n in
  let m_randE = Random.int m in
  let case_end = set_char g (n_randE, m_randE) "E" in
  Array.set g.(n_randE) (m_randE) case_end;

  g
;;