module CharMap = Map.Make (Char)

let () =
  let freq =
    In_channel.(with_open_text "input.txt" input_all)
    |> String.trim |> String.to_seq
    |> Seq.fold_left
         (fun m id ->
           CharMap.add id
             (1 + Option.value ~default:0 (CharMap.find_opt id m))
             m)
         CharMap.empty
  in
  "rvbgyo" |> String.to_seq
  |> Seq.fold_left
       (fun (acc, d) ch ->
         match CharMap.find_opt ch freq with
         | None -> (acc, d - 1)
         | Some count -> (acc + d + (6 * (count - 1)), 5))
       (0, 6)
  |> fst |> Printf.printf "%d\n"

(* Or a cleaner solution with the help of AI
let () =
  let s = String.trim In_channel.(with_open_text "input.txt" input_all) in
  let extra =
    String.fold_left (fun acc ch -> max (String.index "rvbgyo" ch) acc) 0 s
  in
  Printf.printf "%d\n" ((String.length s * 6) - extra)
  *)

