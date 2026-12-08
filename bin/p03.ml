let file_path = Sys.argv.(1)

let grid = Aoc.Util.lines_of_file file_path
  |> List.map(fun line -> line
    |> String.to_seq
    |> Array.of_seq)
  |> Array.of_list
let rows = Array.length grid
let cols = Array.length grid.(1)

let rec pairs = function
  | [] -> []
  | x::xs ->
    let with_x = List.map(fun y -> (x,y)) xs in
    with_x @ pairs xs

(* ---------------- PART 1 ----------------*)

let tbl : (int, int list) Hashtbl.t = Hashtbl.create 16
let () = Array.iteri (fun r row ->
  let hash_cols =
    row
    |> Array.to_seqi
    |> Seq.filter_map(fun (c, ch) -> if ch = '#' then Some c else None)
    |> List.of_seq
  in
  Hashtbl.replace tbl r hash_cols
) grid

let square_cnt = Hashtbl.fold (fun r lst acc ->
  pairs lst
  |> List.fold_left (fun inner_acc (c1, c2) ->
    let d = c2 - c1 in
    let r2 = r + d in
    if r2 < rows && grid.(r2).(c1) = '#' && grid.(r2).(c2) = '#' then
      inner_acc + 1
    else
      inner_acc
  ) acc
) tbl 0

let () = Printf.printf "Answer is : %d\n" square_cnt


(* ---------------- PART 2 ----------------*)

let is_hash r c =
  r >= 0 && r < rows && c >= 0 && c < cols && grid.(r).(c) = '#'

let hashes =
  grid
  |> Array.to_seqi
  |> Seq.concat_map (fun (r, row) ->
    row
    |> Array.to_seqi
    |> Seq.filter_map (fun (c, ch) -> if ch = '#' then Some (r,c) else None))
  |> List.of_seq

let sqr_cnt =
  pairs hashes
  |> List.fold_left(fun acc ((r1, c1), (r2, c2)) ->
    let dr = r2 - r1 in
    let dc = c2 - c1 in
    if dr >= 0 && dc > 0 then
      if is_hash (r1 + dc) (c1 - dr) && is_hash (r2 + dc) (c2 - dr) then
        acc + 1
      else
        acc
    else
        acc
  ) 0

let () = Printf.printf "Rotated squares : %d\n" sqr_cnt
