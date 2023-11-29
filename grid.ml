type grid = int list list (*A CHANGER*)

let read_file c_in =
  Printf.printf "a copier"

(* Grille est un tableau de tableau de cases. 
   Case contient 
     - une coordonnee du tableau dans laquelle elle est situee (colonne, ligne)
     - une chaine de caractères "S" pour Start, "E" pour End, "V" pour Vide
     - une liste de booleens de ses murs au format [h, d, b, g] 
*)