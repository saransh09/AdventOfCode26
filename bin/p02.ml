let file_name = Sys.argv.(1)

let grid = ['r';'o';'y';'g';'b';'v';]
let tbl = Hashtbl.create 6
let () = grid
  |> List.iteri(fun ind ch -> Hashtbl.add tbl ch ind)

(* -------------------------------------------------------------PART 1--------------------------------------------------------------*)

let (final_count, _final_pos) = Aoc.Util.lines_of_file file_name
  |> List.fold_left(fun (prev_count, prev_pos) line ->
    line
      |> String.fold_left(fun (count, pos) ch ->
        let value = Hashtbl.find tbl ch in
        let dist =
        if value > pos then value - pos
        else 6 - pos + value
        in
        (count + dist, pos)
      ) (prev_count, prev_pos)
  ) (0, 0)
let () = Printf.printf "%d\n" final_count

(* -------------------------------------------------------------PART 2--------------------------------------------------------------*)

let freq = Hashtbl.create 6
let () = Aoc.Util.lines_of_file file_name
  |> List.iter(fun line ->
    line
    |> String.iter (fun ch ->
      match Hashtbl.find_opt freq ch with
        | Some count -> Hashtbl.replace freq ch (count + 1)
        | None -> Hashtbl.add freq ch 1
      )
    )

(* sort the freq map in order *)
let (final_ans, _final_pos) = ['r';'v';'b';'g';'y';'o']
  |> List.fold_left (fun (ans, prev_pos) ch ->
    match Hashtbl.find_opt freq ch with
  | None -> (ans, prev_pos)
  | Some count ->
    let pos = Hashtbl.find tbl ch in
    let dist = if pos > prev_pos then pos - prev_pos
    else 6 - prev_pos + pos
    in
    let total_for_colors = dist + (6 * (count - 1)) in
    (ans + total_for_colors, pos)) (0,0)

let () = Printf.printf "%d\n" final_ans
