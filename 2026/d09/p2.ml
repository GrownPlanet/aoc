let fancy_char c =
  let c' =
    match c with
    | '|' -> "│"
    | '-' -> "─"
    | 'F' -> "┌"
    | '7' -> "┐"
    | 'L' -> "└"
    | 'J' -> "┘"
    | '.' -> "."
    | '#' -> "#"
    | c -> String.make 1 c
  in
  print_string c'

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

let find_dot board =
  let rec find_row x y r =
    if x >= Array.length r then None
    else if r.(x) = '.' then Some (x, y)
    else find_row (x + 1) y r
  in
  let rec find_board y =
    if y >= Array.length board then None
    else
      match find_row 0 y board.(y) with
      | None -> find_board (y + 1)
      | Some p -> Some p
  in
  find_board 0

let possible_chars x y board =
  let must_connect =
    all_dirs |> List.filter (can_connect ~ground:false board x y)
  in
  let can_connect =
    all_dirs |> List.filter (can_connect ~ground:true board x y)
  in
  match must_connect with
  | [] ->
      List.map
        (fun a ->
          List.filter_map
            (fun b -> if a = b then None else Some (connect a b))
            can_connect)
        can_connect
      |> List.flatten |> List.sort_uniq compare
  | [ a ] ->
      List.filter_map
        (fun b -> if a = b then None else Some (connect a b))
        can_connect
  | [ a; b ] -> [ connect a b ]
  | _ -> []

let count_loop x y board =
  let ( let* ) = Option.bind in
  let follow x y d =
    let* nd =
      match (board.(y).(x), d) with
      | 'F', Up | 'L', Down -> Some Right
      | 'J', Down | '7', Up -> Some Left
      | 'F', Left | '7', Right -> Some Down
      | 'J', Right | 'L', Left -> Some Up
      | '|', d | '-', d -> Some d
      | _ -> None
    in
    let nx, ny = neighbour x y nd in
    Some (nx, ny, nd)
  in
  let rec aux acc x' y' d =
    if x' = x && y' = y then
      acc
    else
      match follow x' y' d with
      | Some (nx, ny, nd) -> aux (acc + 1) nx ny nd
      | None -> 0
  in
  let d =
    match board.(y).(x) with
    | '7'  -> Right
    | 'J' -> Down
    | 'L' -> Left
    | 'F' -> Up
    | '-' -> Left
    | '|' -> Down
    | _ -> Down (* doesn't matter, will get thrown out in follow anyway *)
  in
  match follow x y d with Some (nx, ny, nd) -> aux 1 nx ny nd | None -> 0

let rec fix_rest board =
  match find_dot board with
  | None -> Some board
  | Some (x, y) -> (
      match possible_chars x y board with
      | [] -> None
      | chars ->
          (* Array.iter (fun r -> Array.iter fancy_char r; print_newline ()) board; *)
          List.find_map
            (fun c ->
              let oc = board.(y).(x) in
              (* Printf.printf "%c\n" c;*)
              board.(y).(x) <- c;
              let loop = count_loop x y board in
              if loop > 0 && loop <> ((140 * 140) - 586) then (
                board.(y).(x) <- oc;
                None)
              else
                match fix_rest board with
                | Some b -> Some b
                | None -> board.(y).(x) <- oc; None)
            chars)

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
    |> Array.of_list |> fix_board |> fix_rest
  in
  match board with
  | None -> failwith "oh no, no solutions"
  | Some board ->
      Array.iter (fun r -> Array.iter fancy_char r; print_newline ()) board;
      Printf.printf "%d\n" (print_time board)
