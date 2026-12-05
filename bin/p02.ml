let file_name = Sys.argv.(1)

let grid = ['r';'o';'y';'g';'b';'v';]
let tbl = Hashtbl.create 6
let () = grid
  |> List.iteri(fun ind ch -> Hashtbl.add tbl ch ind)

(* -------------------------------------------------------------PART 1--------------------------------------------------------------*)

let step (start_pos, count) ch =
  let value = Hashtbl.find tbl ch in
  let dist =
    if value > start_pos then value - start_pos
    else 6 - start_pos + value
  in
  (value, count + dist)

let (_final_pos, final_count) = Aoc.Util.lines_of_file file_name
  |> List.fold_left (fun baton line -> String.fold_left step baton line) (0, 0)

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
