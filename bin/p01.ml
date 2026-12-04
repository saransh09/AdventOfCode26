let filename = Sys.argv.(1)
let inp = Aoc.Util.lines_of_file filename
  |> List.map int_of_string
let tbl = Hashtbl.create 16
let () = List.iter (fun item ->
  match Hashtbl.find_opt tbl item with
  | Some count -> Hashtbl.replace tbl item (count + 1)
  | None -> Hashtbl.add tbl item 1
) inp
let p1_1_ans = Hashtbl.fold(
  fun key count acc -> (key,count) :: acc
) tbl []
|> List.sort(fun (k1,c1) (k2,c2) -> Int.compare c2 c1)
|> List.take 3
|> List.fold_left (fun acc (key, _c) -> acc * key) 1

let () = Printf.printf "%d\n" p1_1_ans

let p1_2_ans = Hashtbl.fold(
  fun key count acc -> (key,count) :: acc
) tbl []
|> List.sort(fun (k1,c1) (k2,c2) -> Int.compare c1 c2)
|> List.take 3
|> List.fold_left (fun acc (key, _c) -> acc * key) 1
let () = Printf.printf "%d\n" p1_2_ans
