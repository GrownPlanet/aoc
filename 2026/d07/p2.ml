type place =
  | Loc of int * int
  | Off of int * int * string
  | Between of string * string

let parse line =
  let prase_location loc =
    match String.split_on_char ',' loc with
    | [ x; y ] -> (int_of_string x, int_of_string y)
    | _ -> failwith "invlid position"
  in
  match String.split_on_char ' ' line with
  | [ name; "is"; "at"; loc ] ->
      let x, y = prase_location loc in
      (name, Loc (x, y))
  | [ name; "is"; loc; "from"; other ] ->
      let x, y = prase_location loc in
      (name, Off (x, y, other))
  | [ name; "is"; "between"; a; "and"; b ] -> (name, Between (a, b))
  | _ -> failwith "invalid input"

let resolved = Hashtbl.create 16

type res = Found of int * int | Resolved | Unresolved

let rec find_x lines =
  let find a = Hashtbl.find_opt resolved a in
  let place p x y =
    Hashtbl.replace resolved p (x, y);
    Printf.printf "%s resolved" p; print_newline ();
    if p = "X" then Found (x, y) else Resolved
  in
  let resolve_off a b xo yo =
    match (find a, find b) with
    | Some _, Some _ -> Resolved
    | Some (x, y), None -> place b (x - xo) (y - yo)
    | None, Some (x, y) -> place a (x + xo) (y + yo)
    | None, None -> Unresolved
  in
  let resolve_between a b c =
    match (find a, find b, find c) with
    | Some _, Some _, Some _ -> Resolved
    | Some _, None, None
    | None, Some _, None
    | None, None, Some _
    | None, None, None ->
        Unresolved
    | None, Some (x1, y1), Some (x2, y2) ->
        place a ((2 * x2) - x1) ((2 * y2) - y1)
    | Some (x1, y1), None, Some (x2, y2) ->
        place b ((x2 + x1) / 2) ((y2 + y1) / 2)
    | Some (x1, y1), Some (x2, y2), None ->
        place c ((2 * x1) - x2) ((2 * y1) - y2)
  in
  let sol, e, r =
    match lines with
    | ((a, Loc (x, y)) as e) :: r -> (place a x y, e, r)
    | ((a, Off (xo, yo, b)) as e) :: r -> (resolve_off a b xo yo, e, r)
    | ((a, Between (b, c)) as e) :: r -> (resolve_between a b c, e, r)
    | _ -> failwith "not found"
  in
  match sol with
  | Found (x, y) -> (x, y)
  | Resolved -> find_x r
  | Unresolved -> find_x (r @ [ e ])

let _ =
  let x, y =
    In_channel.(with_open_text "input.txt" input_lines)
    |> List.map parse |> find_x
  in
  Printf.printf "%d,%d\n" x y
