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

let dist_to f t =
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

module IntSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

let neighbours (x, y) =
  List.map
    (fun (xo, yo) -> (x + xo, y + yo))
    [ (-1, 0); (1, 0); (0, -1); (0, 1) ]

let all_dist_from (x, y) dist =
  let visited = Hashtbl.create 16 in
  Hashtbl.replace visited (x, y) true;
  let rec loop next d =
    if d = 0 then IntSet.of_list next
    else
      let next' =
        List.map neighbours next |> List.flatten
        |> List.filter (fun nb ->
            if Hashtbl.mem visited nb then false
            else (
              Hashtbl.add visited nb true;
              true))
      in
      loop next' (d - 1)
  in
  loop [ (x, y) ] dist

let foldl2 f l =
  match l with [] -> failwith "empty empty" | x :: xs -> List.fold_left f x xs

let dest = 2026

let _ =
  In_channel.(with_open_text "input.txt" input_lines) |> List.iter parse_line;

  let x, y =
    [ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)) ]
    |> List.map (fun (f, p) -> (dist_to f dest, p))
    |> List.map (fun (d, p) -> all_dist_from p d)
    |> foldl2 IntSet.inter
    (* I am not sure min_elt will give the result, but it is my best guess *)
    |> IntSet.min_elt
  in
  Printf.printf "%d,%d\n" x y
