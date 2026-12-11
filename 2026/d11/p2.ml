(* met hints opgelost *)

type cond = G of int | L of int | N
type inst = A of int | S of int

let parse l =
  let parse_cond c =
    match c with
    | [] -> N
    | [ _; _; "<"; x ] ->
        let x = int_of_string x in
        L x
    | [ _; _; ">"; x ] ->
        let x = int_of_string x in
        G x
    | _ -> failwith "invalid condition"
  in
  match String.split_on_char ' ' l with
  | _ :: _ :: _ :: "+" :: x :: cond ->
      let x = int_of_string x in
      let cond = parse_cond cond in
      (A x, cond)
  | _ :: _ :: x :: "-" :: _ :: cond ->
      let x = int_of_string x in
      let cond = parse_cond cond in
      (S x, cond)
  | _ -> failwith "invalid opperation"

let inv inst (f, t) = 
  match inst with
  | A n -> (f - n, t - n)
  | S n -> (n - t, n - f)

let rec merge_ranges = function
  | (f1, t1) :: (f2, t2) :: r when t1 + 1 >= f2 -> merge_ranges ((f1, t2) :: r)
  | (f1, t1) :: r -> (f1, t1) :: merge_ranges r
  | [] -> []

let rec solve lines ranges =
  match lines with
  | [] -> ranges
  | (inst, cond) :: rest ->
      match cond with
      | N -> List.map (inv inst) ranges |> solve rest

      | L m ->
          List.map (fun (f, t) ->
            let inv_f, inv_t = inv inst (f, t) in
            let r1 = if t >= m then Some (max m f, t) else None in
            let r2 = if inv_f < m then Some (inv_f, min (m-1) inv_t) else None in
            List.filter_map (fun f -> f) [r1; r2]
          ) ranges
            |> List.flatten |> List.sort compare |> merge_ranges |> solve rest

      | G m ->
          List.map (fun (f, t) ->
            let inv_f, inv_t = inv inst(f, t) in
            let r1 = if f <= m then Some (f, min m t) else None in
            let r2 = if inv_t > m then Some (max (m-1) inv_f, inv_t) else None in
            List.filter_map (fun f -> f) [r1; r2]
          ) ranges
          |> List.flatten |> List.sort compare |> merge_ranges |> solve rest
          
let () =
  let lines =
    In_channel.(with_open_text "test_input.txt" input_lines)
    |> List.map parse |> List.rev
  in
  solve lines [(2026, 2026)]
  |> List.fold_left (fun acc (f, t) -> acc + (t - f + 1)) 0
  |> Printf.printf "%d\n"
