let f = read_line()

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

let () = dump_file (open_in f)