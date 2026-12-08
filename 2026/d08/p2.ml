let parse lines =
  match lines with
  | [ [ _; seed ]; [ _; _; start ]; [ _; _; len ] ] ->
      (seed, int_of_string start, int_of_string len)
  | _ -> failwith "invalid input"

let find_step n =
  let n = float_of_int n in
  let step = (-1. +. sqrt (1. +. (8. *. n))) /. 2. in
  int_of_float (Float.ceil step)

let val_step step = step * (step + 1) / 2

let rec find_ch seed n =
  if n <= String.length seed then seed.[n - 1]
  else
    let p = n - String.length seed in
    let step = find_step p - 1 in
    let base = val_step step in
    let extra = p - base in
    let inv_extra = step + 2 - extra in
    find_ch seed (step + inv_extra)

let () =
  let seed, start, len =
    In_channel.(with_open_text "input.txt" input_lines)
    |> List.map (String.split_on_char ' ')
    |> parse
  in
  let password =
    String.init len (fun i -> find_ch seed (start + i + 100000000000000))
  in
  print_endline password
