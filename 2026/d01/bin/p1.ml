module IntMap = Map.Make (Int)

let () =
  In_channel.(with_open_text "input.txt" input_lines)
  |> List.map int_of_string
  |> List.fold_left
       (fun m id ->
         IntMap.add id (1 + Option.value ~default:0 (IntMap.find_opt id m)) m)
       IntMap.empty
  |> IntMap.to_list
  |> List.sort (fun (_, a) (_, b) -> compare b a)
  |> List.take 3
  |> List.fold_left (fun acc (i, _) -> acc * i) 1
  |> Printf.printf "%d\n"
