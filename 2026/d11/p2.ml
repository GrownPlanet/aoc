(* met hints opgelost: je hebt ranges nodig + van achter naar voor werken
 (een beetje cope: ranges en achter -> voor waren de oplossingen die ik 
 apart geprobeerd had) *)

type cond = Greater of int | Less of int | None
type inst = Add of int | Sub of int

let parse l =
  let parse_cond c =
    match c with
    | [] -> None
    | [ _; _; "<"; x ] ->
        let x = int_of_string x in
        Less x
    | [ _; _; ">"; x ] ->
        let x = int_of_string x in
        Greater x
    | _ -> failwith "invalid condition"
  in
  match String.split_on_char ' ' l with
  | _ :: _ :: _ :: "+" :: x :: cond ->
      let x = int_of_string x in
      let cond = parse_cond cond in
      (Add x, cond)
  | _ :: _ :: x :: "-" :: _ :: cond ->
      let x = int_of_string x in
      let cond = parse_cond cond in
      (Sub x, cond)
  | _ -> failwith "invalid opperation"

let inv inst (f, t) =
  match inst with Add n -> (f - n, t - n) | Sub n -> (n - t, n - f)

let rec merge_ranges = function
  | (f1, t1) :: (f2, t2) :: r when t1 + 1 >= f2 -> merge_ranges ((f1, t2) :: r)
  | x :: r -> x :: merge_ranges r
  | [] -> []

let rec solve lines ranges =
  (* List.iter (fun (f, t) -> Printf.printf "%d - %d\n" f t) ranges; print_newline (); *)
  let new_range cond inst (f, t) =
    let inv_f, inv_t = inv inst (f, t) in
    match cond with
    | Less m ->
        let r1 = if t >= m then Some (max m f, t) else None in
        let r2 = if inv_f < m then Some (inv_f, min (m - 1) inv_t) else None in
        List.filter_map (fun f -> f) [ r1; r2 ]
    | Greater m ->
        let r1 = if f <= m then Some (f, min m t) else None in
        let r2 = if inv_t > m then Some (max (m + 1) inv_f, inv_t) else None in
        List.filter_map (fun f -> f) [ r1; r2 ]
    | None -> [ (inv_f, inv_t) ]
  in
  match lines with
  | [] -> ranges
  | (inst, cond) :: rest ->
      List.map (new_range cond inst) ranges
      |> List.flatten
      |> List.sort (fun (f1, _) (f2, _) -> compare f1 f2)
      |> merge_ranges |> solve rest

let () =
  let lines =
    In_channel.(with_open_text "input.txt" input_lines)
    |> List.map parse |> List.rev
  in
  let s =
    solve lines [ (2026, 2026) ]
    |> List.fold_left (fun acc (f, t) -> acc + (t - f + 1)) 0
  in
  Printf.printf "%d\n" s
