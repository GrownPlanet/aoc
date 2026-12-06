let cons = Hashtbl.create 16
let vals = Hashtbl.create 16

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

let bfs from =
  let q = Queue.create () in
  Queue.push from q;
  while not (Queue.is_empty q) do
    let x = Queue.pop q in
    let v = Option.value ~default:Int.max_int (Hashtbl.find_opt vals x) in
    let c =
      Hashtbl.find_all cons x
      |> List.filter (fun t ->
          Option.value ~default:Int.max_int (Hashtbl.find_opt vals t) > v + 1)
    in
    List.iter
      (fun t ->
        Hashtbl.replace vals t (v + 1);
        Queue.push t q)
      c
  done

let () =
  In_channel.(with_open_text "input.txt" input_lines) |> List.iter parse_line;

  Hashtbl.to_seq_keys cons
  |> Seq.filter (fun x -> List.length (Hashtbl.find_all cons x) = 2)
  |> Seq.iter (fun x ->
      Hashtbl.replace vals x 0;
      bfs x);

  Hashtbl.to_seq vals
  |> Seq.fold_left
       (fun (ax, av) (x, v) -> if av > v then (ax, av) else (x, v))
       (0, 0)
  |> fst |> Printf.printf "%d\n"
