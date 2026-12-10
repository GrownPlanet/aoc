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

let bfs grid shelters robot =
  let h = Array.length grid in
  let w = String.length grid.(0) in

  let in_bounds x y = 0 <= x && x < w && 0 <= y && y < h in

  let q = Queue.create () in
  let vis = Hashtbl.create 16 in
  let spath = ref 0 in
  Queue.add (robot, 0) q;
  Hashtbl.replace vis robot true;
  while (not (Queue.is_empty q)) && !spath = 0 do
    let (x, y), d = Queue.pop q in
    if List.mem (x, y) shelters then spath := d
    else
      [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
      |> List.filter (fun (x, y) -> in_bounds x y && grid.(y).[x] <> '#')
      |> List.iter (fun (x, y) ->
          if not (Hashtbl.mem vis (x, y)) then (
            Hashtbl.replace vis (x, y) true;
            Queue.push ((x, y), d + 1) q))
  done;
  !spath

let solve grid =
  let robots = find grid '@' in
  let shelters = find grid 'S' in
  List.map (bfs grid shelters) robots |> List.fold_left ( + ) 0

let () =
  In_channel.(with_open_text "input.txt" input_lines)
  |> split_on_empty [] |> List.map solve |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
