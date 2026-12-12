(* solved with hints and solutions from other people *)

let parse_room r =
  let rec get_block acc r =
    match r with
    | "" :: xs -> (List.rev acc, xs)
    | x :: xs -> get_block (x :: acc) xs
    | [] -> (List.rev acc, [])
  in
  let r = List.drop 1 r in
  let recursive, r = get_block [] r in
  let mundane, r = get_block [] r in
  let r = List.drop 1 r in
  (Array.of_list recursive, Array.of_list mundane, r)

let rec parse = function
  | [] -> []
  | l :: r -> (
      match String.split_on_char ' ' l with
      | [ "Room"; id ] ->
          let id = id.[1] in
          let recursive, mundane, r = parse_room r in
          (id, recursive, mundane) :: parse r
      | _ -> failwith "invalid input")

type dir = Up | Down | Left | Right

let all_dirs = [ Up; Down; Left; Right ]

let dts = function
  | Up -> "Up"
  | Down -> "Down"
  | Left -> "Left"
  | Right -> "Right"

let sort_dir = function
  | Up, Down | Down, Up -> (Up, Down)
  | Up, Left | Left, Up -> (Up, Left)
  | Up, Right | Right, Up -> (Up, Right)
  | Down, Left | Left, Down -> (Down, Left)
  | Down, Right | Right, Down -> (Down, Right)
  | Left, Right | Right, Left -> (Left, Right)
  | _ -> failwith "invalid dir pair"

(* EXTREMELY jankey, but if it works *)
let connect alg =
  let upc = alg Up [ Down; Left; Right ] in
  let downc = alg Down [ Left; Right ] in
  let leftc = alg Left [ Right ] in

  let updown = List.nth upc 0 in
  let upleft = List.nth upc 1 in
  let upright = List.nth upc 2 in
  let downleft = List.nth downc 0 in
  let downright = List.nth downc 1 in
  let leftright = List.nth leftc 0 in

  [
    (Up, Down, updown);
    (Up, Left, upleft);
    (Up, Right, upright);
    (Down, Left, downleft);
    (Down, Right, downright);
    (Left, Right, leftright);
  ]

let initial_bfs room start targets =
  let h = Array.length room in
  let w = String.length room.(0) in

  let my, mx = ((h - 1) / 2, (w - 1) / 2) in
  let dir_to_pos = function
    | Up -> (mx, 0)
    | Down -> (mx, h - 1)
    | Left -> (0, my)
    | Right -> (w - 1, my)
  in

  let start = dir_to_pos start in
  let targets = List.map dir_to_pos targets in

  let in_bounds x y = 0 <= y && y < h && 0 <= x && x < w in

  let q = Queue.create () in
  let seen = Hashtbl.create 16 in
  Queue.add start q;
  Hashtbl.add seen start 1;

  while not (Queue.is_empty q) do
    let x, y = Queue.pop q in
    let d = Hashtbl.find seen (x, y) in
    [ (x + 1, y); (x - 1, y); (x, y + 1); (x, y - 1) ]
    |> List.filter (fun (x, y) -> in_bounds x y && room.(y).[x] <> '#')
    |> List.iter (fun (x, y) ->
        if not (Hashtbl.mem seen (x, y)) then (
          Hashtbl.add seen (x, y) (d + 1);
          Queue.add (x, y) q))
  done;
  List.map (Hashtbl.find_opt seen) targets

let rec smallest_dist q dist =
  match q with
  | [] -> None
  | x :: xs ->
      let rec aux distance v = function
        | x :: xs ->
            let d = Hashtbl.find dist x in
            if d < distance then aux d x xs else aux distance v xs
        | [] -> (v, distance)
      in
      Some (aux (Hashtbl.find dist x) x xs)

let rec dijkstra rooms id depth mem f t =
  let f, t = sort_dir (f, t) in
  match Hashtbl.find_opt mem (id, f, t, depth) with
  | Some v -> v
  | None ->
      let room = Hashtbl.find rooms id in

      let h = Array.length room in
      let w = String.length room.(0) in

      let in_bounds x y = 0 <= y && y < h && 0 <= x && x < w in

      let my, mx = ((h - 1) / 2, (w - 1) / 2) in
      let dir_to_pos dir =
        match dir with
        | Up -> (mx, 0, dir)
        | Down -> (mx, h - 1, dir)
        | Left -> (0, my, dir)
        | Right -> (w - 1, my, dir)
      in

      let move_in_dir x y = function
        | Up -> (x, y - 1, Down)
        | Down -> (x, y + 1, Up)
        | Left -> (x - 1, y, Right)
        | Right -> (x + 1, y, Left)
      in

      let dist = Hashtbl.create 16 in
      let p = dir_to_pos f in
      let q = [ p ] in
      Hashtbl.add dist p 0;

      let rec loop q =
        match smallest_dist q dist with
        | None -> ()
        | Some ((x, y, dir), d) ->
            let q = List.filter (fun r -> r <> (x, y, dir)) q in
            let n =
              all_dirs
              |> List.filter (fun t -> dir <> t)
              |> List.filter_map (fun t ->
                  match dijkstra rooms room.(y).[x] (depth - 1) mem dir t with
                  | Some d -> Some (t, d)
                  | None -> None)
              |> List.filter_map (fun (t, ed) ->
                  let nx, ny, ndir = move_in_dir x y t in
                  if not (Hashtbl.mem dist (nx, ny, ndir)) then Hashtbl.add dist (nx, ny, ndir) (d + ed);
                  if in_bounds nx ny then Some (nx, ny, ndir) else None)
            in
            loop (n @ q)
      in
      loop q;

      all_dirs
      |> List.filter (fun d -> d <> f)
      |> List.iter (fun d ->
          let x, y, dir = dir_to_pos d in
          let x, y, dir2 = move_in_dir x y dir in
          let v = Hashtbl.find_opt dist (x,y,dir2) in
          Hashtbl.add mem (id, f, d, depth) v;
        );
      Hashtbl.find mem (id, f, t, depth)

(* from input data: you can only go from the middle *)
let () =
  let recrooms = Hashtbl.create 16 in
  let mem = Hashtbl.create 1024 in
  let depth = 9 in
  In_channel.(with_open_text "input.txt" input_lines)
  |> parse
  |> List.iter (fun (id, recroom, munroom) ->
      Hashtbl.add recrooms id recroom;
      List.iter
        (fun (f, t, v) -> Hashtbl.add mem (id, f, t, 0) v)
        (connect (initial_bfs munroom)));
  match dijkstra recrooms 'T' depth mem Left Right with
  | Some v -> Printf.printf "%d\n" (v - 1)
  | None -> Printf.printf "No solution found\n"
