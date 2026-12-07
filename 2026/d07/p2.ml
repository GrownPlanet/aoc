type loc =
  | Loc of int * int
  | Off of int * int * string
  | Between of string * string
  | Ext of string * string

let graph = Hashtbl.create 16

let parse line =
  let prase_location loc =
    match String.split_on_char ',' loc with
    | [ x; y ] -> (int_of_string x, int_of_string y)
    | _ -> failwith "invalid position"
  in
  match String.split_on_char ' ' line with
  | [ name; "is"; "at"; loc ] ->
      let x, y = prase_location loc in
      Hashtbl.add graph name (Loc (x, y))
  | [ a; "is"; loc; "from"; b ] ->
      let xo, yo = prase_location loc in
      Hashtbl.add graph a (Off (xo, yo, b));
      Hashtbl.add graph b (Off (-xo, -yo, a))
  | [ a; "is"; "between"; b; "and"; c ] ->
      Hashtbl.add graph a (Between (b, c));
      Hashtbl.add graph b (Ext (c, a));
      Hashtbl.add graph c (Ext (b, a))
  | _ -> failwith "invalid input"

let ( let* ) = Option.bind

module SSet = Set.Make (String)

let rec pos from vis =
  if SSet.mem from vis then None
  else
    let vis' = SSet.add from vis in

    let normal_between a b =
      let* xa, ya = pos a vis' in
      let* xb, yb = pos b vis' in
      Some ((xa + xb) / 2, (ya + yb) / 2)
    in

    let get_all_ext =
      List.filter_map (function Ext (a, b) -> Some (a, b) | _ -> None)
    in

    let same_between a b =
      let av = Hashtbl.find_all graph a |> get_all_ext in
      let bv = Hashtbl.find_all graph b |> get_all_ext in
      let* comm =
        List.find_map
          (fun (c, d) ->
            List.find_map
              (fun (e, f) ->
                if (c = e || c = f) && c <> from then Some c
                else if (d = e || d = f) && d <> from then Some d
                else None)
              bv)
          av
      in
      let vis'' = vis' |> SSet.add a |> SSet.add b in
      pos comm vis''
    in

    let get_all_off =
      List.filter_map (function
        | Off (xo, yo, a) -> Some (xo, yo, a)
        | _ -> None)
    in

    let off_between a b =
      let av = Hashtbl.find_all graph a |> get_all_off in
      let bv = Hashtbl.find_all graph b |> get_all_off in
      List.find_map
        (fun (xo1, yo1, c) ->
          List.find_map
            (fun (xo2, yo2, d) ->
              let* x, y = same_between c d in
              Some (x + ((xo1 + xo2) / 2), y + ((yo1 + yo2) / 2)))
            bv)
        av
    in

    let normal_ext a b =
      let* xa, ya = pos a vis' in
      let* xb, yb = pos b vis' in
      Some ((2 * xb) - xa, (2 * yb) - ya)
    in

    let same_ext a b =
      let bv = Hashtbl.find_all graph a |> get_all_ext in
      let* comm =
        List.find_map
          (fun (c, d) -> if d = b && c <> from then Some c else None)
          bv
      in
      let vis'' = vis' |> SSet.add a |> SSet.add b in
      pos comm vis''
    in

    let* x, y =
      Hashtbl.find_all graph from
      |> List.find_map (fun l ->
          match l with
          | Loc (x, y) -> Some (x, y)
          | Ext (a, b) ->
              [ normal_ext; same_ext ] |> List.find_map (fun f -> f a b)
          | Between (a, b) ->
              [ normal_between; same_between; off_between ]
              |> List.find_map (fun f -> f a b)
          | Off (xo, yo, a) ->
              let* x, y = pos a vis' in
              Some (x + xo, y + yo))
    in
    Hashtbl.add graph from (Loc (x, y));
    Some (x, y)

let () =
  In_channel.(with_open_text "input.txt" input_lines) |> List.iter parse;
  match pos "X" SSet.empty with
  | Some (x, y) -> Printf.printf "%d,%d\n" x y
  | None -> Printf.printf "no solution found, check input"
