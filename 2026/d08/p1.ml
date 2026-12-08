let parse lines =
  match lines with
  | [ [ _; seed ]; [ _; _; start ]; [ _; _; len ] ] ->
      (seed, int_of_string start, int_of_string len)
  | _ -> failwith "invalid input"

let rec build_s s len subi subl =
  if String.length s >= len then s
  else 
    let s' = String.sub s subi subl in
    let s' = String.init subl ( fun i ->  s'.[subl - i - 1]) in
    build_s (String.concat "" [ s; s' ]) len (subi + 1) (subl + 1)

let () =
  let seed, start, len =
    In_channel.(with_open_text "input.txt" input_lines)
    |> List.map (String.split_on_char ' ')
    |> parse
  in
  let s = build_s seed (start + len) 0 1 in
  print_endline (String.sub s (start-1) len)
