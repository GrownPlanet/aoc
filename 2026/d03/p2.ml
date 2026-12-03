let map =
  In_channel.(with_open_text "input.txt" input_lines)
  |> List.map (fun s -> String.to_seq s |> Array.of_seq)
  |> Array.of_list

let h = Array.length map
let w = Array.length map.(0)

let in_bounds x y xo yo =
  let x2, y2 = (x + xo, y + yo) in
  let x3, y3 = (x2 - yo, y2 + xo) in
  let x4, y4 = (x3 - xo, y3 - yo) in
  0 <= x && x < w && 0 <= x2 && x2 < w && 0 <= x3 && x3 < w && 0 <= x4 && x4 < w
  && 0 <= y && y < h && 0 <= y2 && y2 < h && 0 <= y3 && y3 < h && 0 <= y4
  && y4 < h

let is_sq x y xo yo =
  let x2, y2 = (x + xo, y + yo) in
  let x3, y3 = (x2 - yo, y2 + xo) in
  let x4, y4 = (x3 - xo, y3 - yo) in
  map.(y).(x) = '#'
  && map.(y2).(x2) = '#'
  && map.(y3).(x3) = '#'
  && map.(y4).(x4) = '#'

let rec scan_down x y xo yo =
  if not (in_bounds x y xo yo) then 0
  else Bool.to_int (is_sq x y xo yo) + scan_down x y xo (yo + 1)

let count_squares x y =
  let rec loop xo count =
    if xo >= w - x then count else loop (xo + 1) (count + scan_down x y xo 0)
  in
  loop 1 0

let () =
  Array.mapi
    (fun y r ->
      Array.mapi (fun x c -> if c = '#' then count_squares x y else 0) r
      |> Array.fold_left ( + ) 0)
    map
  |> Array.fold_left ( + ) 0 |> Printf.printf "%d\n"
