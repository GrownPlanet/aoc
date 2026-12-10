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

let bfs grid shelters robots =
  let move xo yo =
    List.map (fun (x, y) ->
        let nx = x + xo in
        let ny = y + yo in
        if grid.(ny).[nx] = '#' then (x, y) else (nx, ny))
  in

  let q = Queue.create () in
  let vis = Hashtbl.create 16 in
  let spath = ref 0 in

  Queue.add (robots, 0) q;
  Hashtbl.replace vis robots true;

  while (not (Queue.is_empty q)) && !spath = 0 do
    let robots, d = Queue.pop q in
    if List.for_all (fun (x, y) -> List.mem (x, y) shelters) robots then
      spath := d
    else
      [ (-1, 0); (1, 0); (0, -1); (0, 1) ]
      |> List.map (fun (xo, yo) -> move xo yo robots)
      |> List.iter (fun robots ->
          if not (Hashtbl.mem vis robots) then (
            Hashtbl.replace vis robots true;
            Queue.push (robots, d + 1) q))
  done;

  !spath

let solve grid =
  let robots = find grid '@' in
  let shelters = find grid 'S' in
  let s = bfs grid shelters robots in
  print_endline "done one...";
  s

let () =
  In_channel.(with_open_text "test_input.txt" input_lines)
  |> split_on_empty []
  (* |> List.map solve *)
  |> List.map (fun chunk -> Domain.spawn (fun () -> (solve) chunk))
  |> List.map Domain.join
  |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
