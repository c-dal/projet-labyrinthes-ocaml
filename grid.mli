(* Grille est un tableau de tableau de cases, contient au moins une case. 
   Case contient 
     - une coordonnee du tableau dans laquelle elle est situee (ligne, colonne)
     - une chaine de caractères "S" pour Start, "E" pour End, "N" pour Vide (Not visited), "V" pour Visited
     - une liste de booleens de ses murs au format [h, d, b, g] 
*)

type case
(** Le type des cases d'une grille de labyrinthe *)

type grid
(** Le type des grilles de labyrinthe, contient au moins une case *)

val set_case : grid -> (int*int) -> case
(** [set_case] renvoie une case vide de coordonnées [i], [j] (qui doivent être des indices valides de la grille [g]) *)

val set_char : grid -> (int*int) -> string -> case
(** [set_char] renvoie la case de coordonnées [cd] dans la grille [g] avec son champ char mis à [ch]. Les seuls valeurs possibles pour [ch] sont 'S', 'E', 'N', 'V', sinon rien ne change. [cd] doivent être des indices valides de la grille [g] *)

val add_wall : grid -> (int*int) -> string -> case
(** [add_wall] renvoie la case de coordonnées [cd] dans la grille [g] avec son mur [m] mis à true. Les seuls valeurs possibles pour [m] sont 'h', 'd', 'b', 'g', sinon aucun mur ne change. [cd] doivent être des indices valides de la grille [g] *)

val del_wall : grid -> (int*int) -> string -> case
(** [del_wall] renvoie la case de coordonnées [cd] dans la grille [g] avec son mur [m] mis à false. Les seuls valeurs possibles pour [m] sont 'h', 'd', 'b', 'g', sinon aucun mur ne change. [cd] doivent être des indices valides de la grille [g] *)

val init_grid : int -> int -> grid
(** [init_grid] crée une grille de [n>0] lignes et [m>0] colonnes dont toutes les cases sont vides et sans murs, et initialise les coordonnées selon les indices du tableau *)

val from_file : string -> grid
(** [from_file c_in] lit les lignes se trouvant dans le descripteur de fichier [c_in] et construit une grille. Peut lever une exception si le fichier n’est pas au bon format *)

val print : grid -> unit
(** [print g] affiche la grille [g] sur la sortie standard *)