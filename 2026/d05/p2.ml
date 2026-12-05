type button =
  | Push of int
  | Mul of int
  | Div of int
  | Replace of char * char
  | Oct
  | Del

let push_button num button =
  match button with
  | Push a -> (num * 10) + a
  | Mul a -> num * a
  | Div a -> num / a
  | Replace (a, b) ->
      string_of_int num
      |> String.map (fun ch -> if ch = a then b else ch)
      |> int_of_string
  | Oct -> int_of_string (Printf.sprintf "%o" num)
  | Del -> num / 10

let parse s =
  let l = String.length s in
  let inn = String.sub s 1 (l - 2) in
  match inn with
  | "oct" -> Oct
  | "bksp" -> Del
  | _ when String.starts_with ~prefix:"*" inn ->
      Mul (int_of_string (String.sub inn 1 (l - 3)))
  | _ when String.starts_with ~prefix:"/" inn ->
      Div (int_of_string (String.sub inn 1 (l - 3)))
  | _ when String.contains inn '-' -> Replace (inn.[0], inn.[3])
  | _ -> Push (int_of_string inn)

let input =
  In_channel.(with_open_text "test_input.txt" input_all)
  |> String.trim |> String.split_on_char ' ' |> List.map parse

module IntSet = Set.Make (Int)

let rec try_all mem set num =
  if num / 10000 > 0 || IntSet.mem num set then None
  else 
    let mem = IntSet.add num mem in
    Some
      (List.fold_left
         (fun s but ->
           match try_all mem s (push_button num but) with
           | None -> IntSet.add num s
           | Some s -> s)
         set input)

let () =
  match try_all IntSet.empty IntSet.empty 0 with
  | None -> failwith "len 0 > 4(!!!)"
  | Some s -> IntSet.to_list s |> List.fold_left ( + ) 0 |> Printf.printf "%d\n"
