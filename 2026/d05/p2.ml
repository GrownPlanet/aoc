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

let rec bfs set prev_len =
  let new_set =
    IntSet.to_list set
    |> List.map (fun n ->
        List.map (fun f -> f n) input
        |> List.filter (fun n -> String.length (string_of_int n) <= 4))
    |> List.flatten |> IntSet.of_list
  in
  let len = IntSet.cardinal new_set in
  if len = prev_len then new_set else bfs new_set len

let () =
  bfs (IntSet.add 0 IntSet.empty) 0
  |> IntSet.to_list |> List.fold_left ( + ) 0 |> Printf.printf "%d\n"
