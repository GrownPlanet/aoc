module CoordSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

let cons = Hashtbl.create 16

let parse_line l =
  match String.split_on_char '-' l with
  | [ f; t ] ->
      let f = int_of_string f in
      let t = List.map int_of_string (String.split_on_char ',' t) in
      List.iter
        (fun t ->
          Hashtbl.add cons f t;
          Hashtbl.add cons t f)
        t
  | _ -> failwith "invalid input"

let bfs_dist f t =
  let q = Queue.create () in
  let visited = Hashtbl.create 16 in
  Queue.push (f, 0) q;
  Hashtbl.replace visited f true;
  let rec loop () =
    let x, d = Queue.pop q in
    if x = t then d
    else (
      Hashtbl.find_all cons x
      |> List.filter (fun nb -> not (Hashtbl.mem visited nb))
      |> List.iter (fun nb ->
          Hashtbl.replace visited nb true;
          Queue.push (nb, d + 1) q);
      loop ())
  in
  loop ()

let neighbours (x, y) = [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]

let frontier_at_dist (x, y) dist =
  let visited = Hashtbl.create 16 in
  Hashtbl.replace visited (x, y) true;
  let rec loop frontier d =
    if d = 0 then CoordSet.of_list frontier
    else
      let next' =
        List.map neighbours frontier
        |> List.flatten
        |> List.filter (fun nb ->
            if Hashtbl.mem visited nb then false
            else (
              Hashtbl.add visited nb true;
              true))
      in
      loop next' (d - 1)
  in
  loop [ (x, y) ] dist

let _ =
  In_channel.(with_open_text "input.txt" input_lines) |> List.iter parse_line;

  let dest = 2026 in
  let fixed = [ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)); (944, (21,33)) ] in
  let sets =
    List.map (fun (f, p) -> (bfs_dist f dest, p)) fixed
    |> List.map (fun (d, p) -> frontier_at_dist p d)
  in
  let common =
    match sets with
    | [] -> failwith "no points"
    | x :: xs -> List.fold_left CoordSet.inter x xs
  in
  (* Solution is not guaranteed to be unique, you can add points that do
     have an unique solution to fixed points to find the unique solution.
     For this input you can add (944, (21, 33)) to the fixed points (got this
     through trail and error) *)
  CoordSet.iter (fun (x,y) -> Printf.printf "%d,%d\n" x y) common
