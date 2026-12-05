module IntSet = Set.Make (Int)

let parse s =
  let parse_ch c = int_of_char c - int_of_char '0' in
  match (s.[1], s.[2]) with
  | 'o', _ -> fun n -> int_of_string (Printf.sprintf "%o" n)
  | 'b', _ -> fun n -> n / 10
  | '*', d ->
      let a = parse_ch d in
      fun n -> n * a
  | '/', d ->
      let a = parse_ch d in
      fun n -> n / a
  | a, '-' ->
      let b = s.[4] in
      fun n ->
        string_of_int n
        |> String.map (fun ch -> if ch = a then b else ch)
        |> int_of_string
  | d, _ ->
      let a = parse_ch d in
      fun n -> (n * 10) + a

let input =
  In_channel.(with_open_text "input.txt" input_all)
  |> String.trim |> String.split_on_char ' ' |> List.map parse

let rec try_all set num depth =
  if depth = 0 then IntSet.add num set
  else List.fold_left (fun s but -> try_all s (but num) (depth - 1)) set input

let () =
  try_all IntSet.empty 0 3 |> IntSet.to_list |> List.fold_left ( + ) 0
  |> Printf.printf "%d\n"
