type case = {
  coord : (int * int); (* de (0 0) à (n-1 m-1) (numero de ligne, numero de colonne) *)
  char : string;
  walls : bool array;
}

type grid = (case array) array

let init_case g i j =
  if i < 0 || j < 0 || i >= Array.length g || j >= Array.length g.(0) then failwith "Coordonnées invalides"
  else {coord = (i, j); char = "N"; walls = Array.make 4 false}

let set_case g cd ch w =
  let i, j = cd in 
  if i < 0 || j < 0 || i >= Array.length g || j >= Array.length g.(0) then failwith "Coordonnées invalides"
  (* il faut penser à changer les coordonnees de la case si elles sont a -1,-1 *)
  else {coord = cd; char = ch; walls = w} (* il ne faut pas creer une nouvelle case, mais changer les infos de celle souhaitee *)

let init_grid n m =
  Array.make_matrix n m {coord = (-1, -1); char = "N"; walls = Array.make 4 false}

let set_grid g c =
  let i, j = c.coord in
  if (List.length g) > i then 0
  else 1

let from_file =
  Printf.printf "a faire";

let print =
  Printf.printf "a faire";