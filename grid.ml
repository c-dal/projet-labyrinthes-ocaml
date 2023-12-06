type case = {
  coord : (int * int); (* de (0 0) à (n-1 m-1) (numero de ligne, numero de colonne) *)
  char : string;
  walls : bool array;
}

type grid = (case array) array

let init_case i j g =
  if i < 0 || j < 0 || i >= Array.length g || j >= Array.length g.(0) then failwith "Coordonnées invalides"
  else {coord = (i, j); char = "N"; walls = Array.make 4 false}

let set_case cd ch w =
  {coord = cd; char = ch; walls = w}

let init_grid n m =
  Array.make_matrix n m

let set_grid g c =
  let i, j = c.coord in
  if (List.length g) > i then 0
  else 1

let from_file =
  Printf.printf "a faire";

let print =
  Printf.printf "a faire";