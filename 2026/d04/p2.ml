let min_len str =
  let try_len len =
    let subs = Array.make len '-' in
    String.to_seqi str
    |> Seq.map (fun (i, ch) ->
        match subs.(i mod len) with
        | och when och = ch || ch = '?' -> true
        | '-' ->
            subs.(i mod len) <- ch;
            true
        | _ -> false)
    |> Seq.fold_left ( && ) true
  in

  let rec aux len =
    if len >= String.length str then String.length str
    else if try_len len then len
    else aux (len + 1)
  in

  aux 1

let () =
  In_channel.(with_open_text "input.txt" input_all)
  |> String.to_seq |> Seq.filter (fun ch -> ch <> '\n')
  |> String.of_seq
  |> min_len |> Printf.printf "%d\n"
