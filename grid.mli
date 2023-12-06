(* Grille est un tableau de tableau de cases. 
   Case contient 
     - une coordonnee du tableau dans laquelle elle est situee (colonne, ligne)
     - une chaine de caractères "S" pour Start, "E" pour End, "N" pour Vide (Not visited), "V" pour Visited
     - une liste de booleens de ses murs au format [h, d, b, g] 
*)

type case
(** Le type des cases d'une grille de labyrinthe **)

type grid
(** Le type des grilles de labyrinthe **)

val from_file : in_channel -> grid
(** [from_file c_in] lit les lignes se trouvant dans le descripteur de fichier [c_in] et construit une grille. Peut lever une exception si le fichier n’est pas au bon format **)

val print : grid -> unit
(** [print g] affiche la grille [g] sur la sortie standard **)


