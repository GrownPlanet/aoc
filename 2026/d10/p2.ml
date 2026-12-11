let rec split_on_empty acc l =
  match l with
  | "" :: xs -> Array.of_list (List.rev acc) :: split_on_empty [] xs
  | x :: xs -> split_on_empty (x :: acc) xs
  | [] -> [ Array.of_list (List.rev acc) ]

let find grid ch =
  let h = Array.length grid in
  let scan_row y =
    String.to_seqi grid.(y)
    |> Seq.filter_map (fun (x, c) -> if c = ch then Some (x, y) else None)
    |> List.of_seq
  in
  let rec scan_grid y = if y >= h then [] else scan_row y @ scan_grid (y + 1) in
  scan_grid 0

type dir = Left | Right | Down | Up

let inv = function Left -> Right | Right -> Left | Up -> Down | Down -> Up

let dir_of_offset dx dy =
  match (dx, dy) with
  | -1, 0 -> Left
  | 1, 0 -> Right
  | 0, 1 -> Down
  | 0, -1 -> Up
  | _ -> failwith "invalid dx/dy"

let move_in_dir x y = function
  | Left -> (x - 1, y)
  | Right -> (x + 1, y)
  | Up -> (x, y - 1)
  | Down -> (x, y + 1)

let print_dir = function
  | Left -> print_char 'L'
  | Right -> print_char 'R'
  | Up -> print_char 'U'
  | Down -> print_char 'D'

let try_hd = function x :: _ -> Some x | [] -> None

let bfs grid shelters robot =
  let q = Queue.create () in
  let vis = Hashtbl.create 16 in
  let s = ref (0, 0) in
  Queue.add (robot, 0) q;
  Hashtbl.replace vis robot robot;
  while (not (Queue.is_empty q)) && !s = (0, 0) do
    let (x, y), d = Queue.pop q in
    if List.mem (x, y) shelters then s := (x, y)
    else
      [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
      |> List.filter (fun (nx, ny) -> grid.(ny).[nx] <> '#')
      |> List.iter (fun (nx, ny) ->
          if not (Hashtbl.mem vis (nx, ny)) then (
            Hashtbl.replace vis (nx, ny) (x, y);
            Queue.push ((nx, ny), d + 1) q))
  done;
  let rec reconstruct_path (x, y) =
    match Hashtbl.find vis (x, y) with
    | px, py when (px, py) = robot -> [ dir_of_offset (x - px) (y - py) ]
    | px, py -> dir_of_offset (x - px) (y - py) :: reconstruct_path (px, py)
  in
  List.rev (reconstruct_path !s)

let combine_solutions grid robots paths =
  let move_robot (x, y) path dir =
    let x', y' = move_in_dir x y dir in
    match (grid.(y').[x'], path) with
    | '#', _ -> ((x, y), path)
    | _, h :: t when h = dir -> ((x', y'), t)
    | _, _ -> ((x', y'), inv dir :: path)
  in

  let rec move_robots robots paths dir =
    match (robots, paths) with
    | [], [] -> ([], [])
    | rx :: rxs, px :: pxs ->
        let rx, px = move_robot rx px dir in
        let rxs, pxs = move_robots rxs pxs dir in
        (rx :: rxs, px :: pxs)
    | _ -> failwith "amount of robots does not equal amount of paths"
  in

  let q = Queue.create () in
  let vis = Hashtbl.create 16 in
  Queue.add (robots, paths, []) q;
  Hashtbl.replace vis robots true;

  let rec loop () =
    let robots, paths, path = Queue.pop q in
    if List.for_all (fun p -> List.length p = 0) paths then path
    else
      let dirs = List.filter_map try_hd paths |> List.sort_uniq compare in
      dirs
      |> List.map (fun d -> (d, move_robots robots paths d))
      |> List.iter (fun (d, (robots', paths')) ->
          if not (Hashtbl.mem vis robots') then
            (Hashtbl.replace vis robots' true;
             Queue.add (robots', paths', d :: path))
              q);
      loop ()
  in
  loop ()

let animate grid robots sol =
  let move_robot (x, y) dir =
    let x', y' = move_in_dir x y dir in
    match grid.(y').[x'] with
    | '#' -> (x, y)
    | _ -> (x', y')
  in
  let r' = ref robots in
  List.iter
    (fun d ->
      Array.iteri (fun y s -> String.iteri (fun x c -> if List.mem (x, y) !r' then print_char 'O' else print_char c) s; print_newline ()) grid;
      print_newline ();
      r' := List.map (fun r -> move_robot r d) !r') sol;
      Array.iteri (fun y s -> String.iteri (fun x c -> if List.mem (x, y) !r' then print_char 'O' else print_char c) s; print_newline ()) grid

let solve grid =
  let robots = find grid '@' in
  let shelters = find grid 'S' in
  let sols = List.map (bfs grid shelters) robots in
  let combined = combine_solutions grid robots sols |> List.rev in
  List.iter (fun p -> List.iter print_dir p; print_newline ()) sols; print_newline ();
  List.iter print_dir combined; print_newline (); print_newline ();
  (* animate grid robots combined;*)
  sols |> List.map List.length |> List.fold_left ( + ) 0

let () =
  In_channel.(with_open_text "test_input.txt" input_lines)
  |> split_on_empty [] |> List.map solve |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
