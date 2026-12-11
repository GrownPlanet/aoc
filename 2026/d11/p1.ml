let parse l =
  let parse_cond c =
    match c with
    | [] -> fun _ -> true
    | [ _; _; "<"; x ] ->
        let x = int_of_string x in
        fun a -> a < x
    | [ _; _; ">"; x ] ->
        let x = int_of_string x in
        fun a -> a > x
    | _ -> failwith "invalid condition"
  in
  match String.split_on_char ' ' l with
  | _ :: _ :: _ :: "+" :: x :: cond ->
      let x = int_of_string x in
      let cond = parse_cond cond in
      ((fun a -> a + x), cond)
  | _ :: _ :: x :: "-" :: _ :: cond ->
      let x = int_of_string x in
      let cond = parse_cond cond in
      ((fun a -> x - a), cond)
  | _ -> failwith "invalid opperation"

let exec acc (inst, cond) = if cond acc then inst acc else acc

let _ =
  In_channel.(with_open_text "input.txt" input_lines)
  |> List.map parse |> List.fold_left exec 2026 |> Printf.printf "%d\n"
