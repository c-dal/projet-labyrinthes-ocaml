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

val init_case : grid -> int -> int -> case
(** Prend une grille et deux entiers strictement positifs en paramètre. Renvoie une case vide de coordonnées (i, j), avec i et j des coordonnées compatibles avec la grille g en paramètre **)

val set_case : grid -> (int*int) -> case
(** Prend une grille et des coordonnées en paramètre. Donne les bonnes coordonées à la case qui se trouve à la case (i, j) de la grille en paramètre **)

val init_grid : int -> int -> grid
(** Crée une grille de n lignes et m colonnes dont toutes les cases sont vides et sans murs, et initialise les coordonnées selon les indices du tableau **)

val from_file : in_channel -> grid
(** [from_file c_in] lit les lignes se trouvant dans le descripteur de fichier [c_in] et construit une grille. Peut lever une exception si le fichier n’est pas au bon format **)

val print : grid -> unit
(** [print g] affiche la grille [g] sur la sortie standard **)


