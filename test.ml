open Grid

let from_file_test () =
  let g = from_file "maze_2x1.laby" in
  let my_g = init_grid 2 1 in
  let w1 = Array.make 4 true in
  Array.set w1 2 false;
  let c1 = {coord = (0, 0); char = "E"; walls = w1} in 
  Array.set my_g.(0) 0 c1;
  let w2 = Array.make 4 true in
  Array.set w2 0 false;
  let c2 = {coord = (1, 0); char = "E"; walls = w2} in
  Array.set my_g.(1) 0 c2;
  if my_g = g then Printf.printf "from_file passe les tests."
  else Printf.printf "from_file ne passe pas les tests."















