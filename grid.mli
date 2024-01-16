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
(** [add_wall] renvoie la case de coordonnées [cd] dans la grille [g] avec son mur [w] mis à true. Les seuls valeurs possibles pour [m] sont 'h', 'd', 'b', 'g', sinon aucun mur ne change. [cd] doivent être des indices valides de la grille [g] *)

val del_wall : grid -> (int*int) -> string -> case
(** [del_wall] renvoie la case de coordonnées [cd] dans la grille [g] avec son mur [m] mis à false. Les seuls valeurs possibles pour [m] sont 'h', 'd', 'b', 'g', sinon aucun mur ne change. [cd] doivent être des indices valides de la grille [g] *)

val is_End : grid -> (int*int) -> bool
(** [is_End] renvoie true si la case de coordonnées [cd] dans la grille [g] est la sortie, false sinon *)

val find_Start : grid -> (int*int)
(** [find_Start] renvoie les coordonnées de la case de départ dans la grille [g] *)

val caseH : grid -> (int*int) -> (int*int)
(** [caseH] renvoie les coordonnées du voisin du haut de la case de coordonnées [cd] *)

val caseD : grid -> (int*int) -> (int*int)
(** [caseD] renvoie les coordonnées du voisin de droite de la case de coordonnées [cd] *)

val caseB : grid -> (int*int) -> (int*int)
(** [caseB] renvoie les coordonnées du voisin du bas de la case de coordonnées [cd] *)

val caseG : grid -> (int*int) -> (int*int)
(** [caseG] renvoie les coordonnées du voisin de gauche de la case de coordonnées [cd] *)

val neighbours : grid -> (int*int) -> (int*int) array
(** [neighbours] renvoie un tableau des coordonnées des voisins de la case de coordonnées [cd] *)

val cases_possibles : grid -> (int*int) -> (int*int) array
(** [cases_possibles] renvoie un tableau des coordonnées des cases accessibles à la case de coordonnées [cd], c'est-à-dire sans mur entre *)

val visited : grid -> (int*int) -> bool
(** [visited] renvoie true si la case de coordonnées [cd] dans la grille [g] a déjà été visitée, false sinon *)

val init_grid : int -> int -> grid
(** [init_grid] crée une grille de [n>0] lignes et [m>0] colonnes dont toutes les cases sont vides et sans murs, et initialise les coordonnées selon les indices du tableau *)

val init_full_grid : int -> int -> grid
(** [init_full_grid] crée une grille de [n>0] lignes et [m>0] colonnes dont toutes les cases sont vides et ont 4 murs, et initialise les coordonnées selon les indices du tableau *)

val visited : grid -> (int*int) -> bool
(** [visited] renvoie true si la case de coordonnées [cd] dans la grille [g] a déjà été visitée, false sinon *)

val from_file : string -> grid
(** [from_file c_in] lit les lignes se trouvant dans le descripteur de fichier [c_in] et construit une grille. Peut lever une exception si le fichier n’est pas au bon format *)

val print : grid -> unit
(** [print g] affiche la grille [g] sur la sortie standard *)

val solve_laby : grid -> (int*int)
(** [solve_laby] renvoie les coordonnées de la case end de la grille g ou lève une exception s'il n'y en a pas *)

val generate_laby : int -> int -> grid
(** [generate_laby] renvoie une grille de [n>0] lignes et [m>0] colonnes générée aléatoirement et ayant les propriétés d'un labyrinthe *)