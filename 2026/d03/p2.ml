let map = In_channel.(with_open_text "input.txt" input_lines) |> Array.of_list
let h, w = (Array.length map, String.length map.(0))

let trees =
  List.init h (fun y -> List.init w (fun x -> (x, y)))
  |> List.flatten
  |> List.filter (fun (x, y) -> map.(y).[x] = '#')

let is_square x1 y1 x2 y2 =
  let ib x y = 0 <= x && x < w && 0 <= y && y < h in
  let xo, yo = (x2 - x1, y2 - y1) in
  let x3, y3 = (x2 - yo, y2 + xo) in
  let x4, y4 = (x1 - yo, y1 + xo) in
  ib x3 y3 && ib x4 y4 && map.(y3).[x3] = '#' && map.(y4).[x4] = '#'

let () =
  let count = ref 0 in
  List.iter
    (fun (x1, y1) ->
      List.iter
        (fun (x2, y2) ->
          if x2 > x1 && y2 >= y1 then
            if is_square x1 y1 x2 y2 then count := !count + 1)
        trees)
    trees;
  Printf.printf "%d\n" !count
