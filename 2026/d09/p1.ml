type dir = Up | Down | Left | Right

let all_dirs = [ Up; Down; Left; Right ]

let inv d =
  match d with Up -> Down | Down -> Up | Left -> Right | Right -> Left

let neighbour x y d =
  match d with
  | Up -> (x, y - 1)
  | Down -> (x, y + 1)
  | Left -> (x - 1, y)
  | Right -> (x + 1, y)

let opens ch d =
  match (ch, d) with
  | '|', (Up | Down)
  | '-', (Left | Right)
  | 'L', (Up | Right)
  | 'J', (Up | Left)
  | '7', (Down | Left)
  | 'F', (Down | Right) ->
      true
  | _ -> false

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

let can_connect ~ground board x y d =
  let nx, ny = neighbour x y d in
  if not (in_bounds nx ny board) then false
  else
    let ch = board.(ny).(nx) in
    opens ch (inv d) || (ground && ch = '.')

let rec fix_board board =
  let changes = ref false in

  for y = 0 to Array.length board - 1 do
    for x = 0 to Array.length board.(y) - 1 do
      if board.(y).(x) = '.' then
        let cons =
          all_dirs |> List.filter (can_connect ~ground:true board x y)
        in
        let cons =
          if List.length cons = 2 then cons
          else all_dirs |> List.filter (can_connect ~ground:false board x y)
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
