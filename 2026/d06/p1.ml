let cons = Hashtbl.create 16
let vals = Hashtbl.create 16

let connect a b =
  match Hashtbl.find_opt cons a with
  | Some c -> Hashtbl.replace cons a (b :: c)
  | None -> Hashtbl.add cons a [ b ]

let () =
  In_channel.(with_open_text "input.txt" input_lines)
  |> List.iter (fun l ->
      match String.split_on_char '-' l with
      | [ f; t ] ->
          let f = int_of_string f in
          let t = List.map int_of_string (String.split_on_char ',' t) in
          List.iter
            (fun t ->
              connect f t;
              connect t f)
            t
      | _ -> failwith "invalid input")

let get_val x =
  match Hashtbl.find_opt vals x with
  | None -> Int.max_int
  | Some v -> v

let bfs from =
  let q = Queue.create () in
  let seen = Hashtbl.create 16 in
  Queue.push from q;
  Hashtbl.replace seen 0 true;
  while not (Queue.is_empty q) do
    let x = Queue.pop q in
    let v = get_val x in
    let c =
      Hashtbl.find cons x |> List.filter (fun t -> get_val t > v + 1)
    in
    List.iter (fun t -> 
      Hashtbl.replace vals t (v + 1);
      Queue.push t q
    ) c;
  done

let () =
  Hashtbl.to_seq cons
  |> Seq.filter (fun (_, t) -> List.length t = 2)
  |> Seq.iter (fun (x, _) -> Hashtbl.replace vals x 0; bfs x)

let () =
  Hashtbl.to_seq vals
  |> Seq.fold_left (fun (ax, av) (x, v) -> if av > v then (ax, av) else (x, v)) (0, 0)
  |> fst |> Printf.printf "%d\n"
