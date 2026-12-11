(* Oplossing voor dit probleem heb ik moeten opzoeken *)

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

let move_in_dir x y = function
  | Left -> (x - 1, y)
  | Right -> (x + 1, y)
  | Up -> (x, y - 1)
  | Down -> (x, y + 1)

let bfs grid values robot =
  let q = Queue.create () in
  Queue.add robot q;
  Hashtbl.replace values robot 0;
  while not (Queue.is_empty q) do
    let x, y = Queue.pop q in
    let d = Hashtbl.find values (x, y) in
    [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
    |> List.filter (fun (nx, ny) -> grid.(ny).[nx] <> '#')
    |> List.iter (fun (nx, ny) ->
        if not (Hashtbl.mem values (nx, ny)) then (
          Hashtbl.replace values (nx, ny) (d + 1);
          Queue.push (nx, ny) q))
  done

let a_star grid robots hmap =
  let move_robot dir (x, y) =
    let x', y' = move_in_dir x y dir in
    if grid.(y').[x'] = '#' then (x, y) else (x', y')
  in

  let h robots =
    List.fold_left
      (fun acc (x, y) -> max acc (Hashtbl.find hmap (x, y)))
      0 robots
  in

  let vis = Hashtbl.create 16 in
  let op = Hashtbl.create 16 in
  Hashtbl.replace vis robots 0;
  let heuristic = h robots in
  Hashtbl.add op (0 + heuristic) (robots, 0, heuristic);

  let rec loop i =
    match Hashtbl.find_opt op i with
    | None -> loop (i + 1)
    | Some (robots, g, heuristic) ->
        Hashtbl.remove op i;
        (* If the heuristic is 0, the distance between the robots and shelters is 0 *)
        if heuristic = 0 then g
        else (
          [ Left; Right; Up; Down ]
          |> List.map (fun d -> List.map (move_robot d) robots)
          |> List.iter (fun robots ->
              match Hashtbl.find_opt vis robots with
              | Some g' when g + 1 >= g' -> ()
              | None | Some _ ->
                  Hashtbl.replace vis robots (g + 1);
                  let heuristic = h robots in
                  let f = g + 1 + heuristic in
                  Hashtbl.add op f (robots, g + 1, heuristic));
          loop 0)
  in
  loop heuristic

let solve grid =
  let robots = find grid '@' in
  let shelters = find grid 'S' in
  let values = Hashtbl.create 16 in
  List.iter (bfs grid values) shelters;
  a_star grid robots values

let () =
  In_channel.(with_open_text "input.txt" input_lines)
  |> split_on_empty [] |> List.map solve |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
