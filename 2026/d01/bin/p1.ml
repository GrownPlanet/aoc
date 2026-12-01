module IntMap = Map.Make (Int)

let read file = In_channel.(with_open_text file input_lines)

let rec count m = function
  | [] -> m
  | x :: xs ->
      let m =
        match IntMap.find_opt x m with
        | None -> IntMap.add x 1 m
        | Some n -> IntMap.add x (n + 1) m
      in
      count m xs

let () =
  read "input.txt" |> List.map int_of_string |> count IntMap.empty
  |> IntMap.to_list
  |> List.sort (fun a b -> snd b - snd a)
  |> List.take 3 |> List.map fst |> List.fold_left ( * ) 1 |> print_int;
  print_newline ()
