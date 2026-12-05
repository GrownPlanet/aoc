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

let rec dfs set next =
  match next with
  | [] -> set
  | x :: xs ->
      let n =
        List.map (fun f -> f x) input
        |> List.filter (fun e -> e < 10000 && not (IntSet.mem e set))
      in
      let set = List.fold_left (fun s e -> IntSet.add e s) set n in
      dfs set (n @ xs)

let () =
  dfs (IntSet.add 0 IntSet.empty) [ 0 ]
  |> IntSet.to_list |> List.fold_left ( + ) 0 |> Printf.printf "%d\n"
