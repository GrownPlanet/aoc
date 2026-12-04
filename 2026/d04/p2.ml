let min_len str =
  let try_len len =
    let subs = Array.make len '-' in
    String.to_seqi str
    |> Seq.for_all (fun (i, ch) ->
        match subs.(i mod len) with
        | och when och = ch || ch = '?' -> true
        | '-' ->
            subs.(i mod len) <- ch;
            true
        | _ -> false)
  in

  let rec try_all len =
    if len >= String.length str then String.length str
    else if try_len len then len
    else try_all (len + 1)
  in

  try_all 1

let () =
  In_channel.(with_open_text "input.txt" input_all)
  |> String.to_seq |> Seq.filter (fun ch -> ch <> '\n')
  |> String.of_seq
  |> min_len |> Printf.printf "%d\n"
