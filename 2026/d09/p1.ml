type dir = Up | Down | Left | Right

let inv d =
  match d with Up -> Down | Down -> Up | Left -> Right | Right -> Left

let connect a b =
  match (a, b) with
  | Up, Down | Down, Up -> '|'
  | Left, Right | Right, Left -> '-'
  | Right, Down | Down, Right -> 'F'
  | Left, Down | Down, Left -> '7'
  | Right, Up | Up, Right -> 'L'
  | Left, Up | Up, Left -> 'J'
  | _ -> failwith "you fucking stupid?"

let in_bounds x y board =
  0 <= y && y < Array.length board && 0 <= x && x < Array.length board.(y)

let string_of_dir dir =
  match dir with
  | Up -> "Up"
  | Down -> "Down"
  | Left -> "Left"
  | Right -> "Right"

let mustcon board x y dir =
  match dir with
  | Up ->
      if not (in_bounds x (y - 1) board) then false
      else
        let ch = board.(y - 1).(x) in
        ch = '|' || ch = '7' || ch = 'F'
  | Down ->
      if not (in_bounds x (y + 1) board) then false
      else
        let ch = board.(y + 1).(x) in
        ch = '|' || ch = 'L' || ch = 'J'
  | Left ->
      if not (in_bounds (x - 1) y board) then false
      else
        let ch = board.(y).(x - 1) in
        ch = '-' || ch = 'L' || ch = 'F'
  | Right ->
      if not (in_bounds (x + 1) y board) then false
      else
        let ch = board.(y).(x + 1) in
        ch = '-' || ch = '7' || ch = 'J'

let cancon board x y dir =
  match dir with
  | Up ->
      if not (in_bounds x (y - 1) board) then false
      else
        let ch = board.(y - 1).(x) in
        ch = '|' || ch = '7' || ch = 'F' || ch = '.'
  | Down ->
      if not (in_bounds x (y + 1) board) then false
      else
        let ch = board.(y + 1).(x) in
        ch = '|' || ch = 'L' || ch = 'J' || ch = '.'
  | Left ->
      if not (in_bounds (x - 1) y board) then false
      else
        let ch = board.(y).(x - 1) in
        ch = '-' || ch = 'L' || ch = 'F' || ch = '.'
  | Right ->
      if not (in_bounds (x + 1) y board) then false
      else
        let ch = board.(y).(x + 1) in
        ch = '-' || ch = '7' || ch = 'J' || ch = '.'

let rec fix_board board =
  let changes = ref false in

  for y = 0 to Array.length board - 1 do
    for x = 0 to Array.length board.(y) - 1 do
      let ch = board.(y).(x) in
      if ch = '.' then
        let cons =
          [ Up; Down; Left; Right ] |> List.filter (cancon board x y)
        in
        let cons = if List.length cons = 2 then
          cons else 
          [ Up; Down; Left; Right ] |> List.filter (mustcon board x y)
        in
        match cons with
        | [] | [ _ ] -> ()
        | [ a; b ] ->
            changes := true;
            board.(y).(x) <- connect a b
        | _ -> failwith "oh no"
      else ()
    done
  done;

  if !changes then fix_board board else board

let print_time board =
  let char_time ch =
    match ch with
    | '|' -> 2
    | '-' -> 3
    | 'F' -> 5
    | '7' -> 7
    | 'L' -> 11
    | 'J' -> 13
    | _ -> 0
  in
  let time = ref 0 in
  Array.iteri
    (fun y r ->
      Array.iteri
        (fun x ch -> time := !time + ((1 + (x * 1000) + y) * char_time ch))
        r)
    board;
  !time

let () =
  let board =
    In_channel.(with_open_text "input.txt" input_lines)
    |> List.map (fun s -> String.to_seq s |> Array.of_seq)
    |> Array.of_list |> fix_board
  in
  (* Array.iter (fun r -> Array.iter print_char r; print_newline ()) board; *)
  Printf.printf "%d\n" (print_time board)
