let next str pos ch =
  let l = String.length str in
  let new_pos = String.index str ch in
  let dist = match (new_pos - pos + 1 + l) mod l with 0 -> l | d -> d in
  (dist, new_pos)

let () =
  In_channel.(with_open_text "input.txt" input_all)
  |> String.trim |> String.to_seq
  |> Seq.fold_left
       (fun (acc, pos) ch ->
         let dist, pos = next "roygbv" (pos + 1) ch in
         (acc + dist, pos))
       (0, 0)
  |> fst |> Printf.printf "%d\n"
