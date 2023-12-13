(* Grille est un tableau de tableau de cases. 
   Case contient 
     - une coordonnee du tableau dans laquelle elle est situee (ligne, colonne)
     - une chaine de caractères "S" pour Start, "E" pour End, "N" pour Vide (Not visited), "V" pour Visited
     - une liste de booleens de ses murs au format [h, d, b, g] 
*)

type case
(** Le type des cases d'une grille de labyrinthe **)

type grid
(** Le type des grilles de labyrinthe **)

val set_case : grid -> (int*int) -> string -> bool array -> case
(** Modifie la case de coordonnées cd dans la grille g selon les paramètres ch (E, S, N ou V) et w sa liste de murs **)

val init_grid : int -> int -> grid
(** Crée une grille de n lignes et m colonnes dont toutes les cases sont vides et sans murs, et initialise les coordonnées selon les indices du tableau **)

val from_file : in_channel -> grid
(** [from_file c_in] lit les lignes se trouvant dans le descripteur de fichier [c_in] et construit une grille. Peut lever une exception si le fichier n’est pas au bon format **)

val print : grid -> unit
(** [print g] affiche la grille [g] sur la sortie standard **)


