let map =
  In_channel.(with_open_text "input.txt" input_lines)
  |> List.map (fun s -> String.to_seq s |> Array.of_seq)
  |> Array.of_list

let count_squares x y =
  let max_offset = min (Array.length map - y) (Array.length map.(0) - x) in
  let rec loop o count =
    if o >= max_offset then count
    else
      let sq =
        map.(y + o).(x + o) = '#'
        && map.(y).(x + o) = '#'
        && map.(y + o).(x) = '#'
      in
      loop (o + 1) (count + Bool.to_int sq)
  in
  loop 1 0

let _ =
  Array.mapi
    (fun y r ->
      Array.mapi (fun x c -> if c = '#' then count_squares x y else 0) r
      |> Array.fold_left ( + ) 0)
    map
  |> Array.fold_left ( + ) 0 |> print_int
