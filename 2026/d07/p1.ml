(* can also be solved by p2.ml, just replace "X" with "SHOVEL" *)

type place =
  | Loc of int * int
  | Off of int * int * string
  | Between of string * string

let parse line =
  let prase_location loc =
    match String.split_on_char ',' loc with
    | [ x; y ] -> (int_of_string x, int_of_string y)
    | _ -> failwith "invalid position"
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

let rec find_shovel lines =
  let resolve p x y =
    Hashtbl.replace resolved p (x, y);
    if p = "SHOVEL" then Some (x, y) else None
  in
  match lines with
  | (a, Loc (x, y)) :: r -> (
      match resolve a x y with Some p -> p | None -> find_shovel r)
  | ((a, Off (x1, y1, b)) as e) :: r -> (
      match Hashtbl.find_opt resolved b with
      | Some (x2, y2) -> (
          match resolve a (x1 + x2) (y1 + y2) with
          | Some p -> p
          | None -> find_shovel r)
      | None -> find_shovel (r @ [ e ]))
  | ((a, Between (b, c)) as e) :: r -> (
      match (Hashtbl.find_opt resolved b, Hashtbl.find_opt resolved c) with
      | Some (x1, y1), Some (x2, y2) -> (
          match resolve a ((x1 + x2) / 2) ((y1 + y2) / 2) with
          | Some p -> p
          | None -> find_shovel r)
      | _ -> find_shovel (r @ [ e ]))
  | _ -> failwith "no shovel"

let _ =
  let x, y =
    In_channel.(with_open_text "input.txt" input_lines)
    |> List.map parse |> find_shovel
  in
  Printf.printf "%d,%d\n" x y
