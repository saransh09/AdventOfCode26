let file_path = Sys.argv.(1)

let inp = Aoc.Util.lines_of_file file_path

(* ------------------------------ Part 1 ------------------------------*)
(* The idea is performing a period analysis
if we select the repetition period L = 3
that means for all i + kL should be the same character where i = 0, 1, 2 ...
and where k = 0, 1, 2, 3, ....
and i + kL < len(sequence) *)


let valid_period s l =
  let n = String.length s in
  let rec check_stride i expected =
  if i >= n then true
  else
    match s.[i], expected with
    | '?', _ -> check_stride (i+l) expected
    | ch, None -> check_stride (i+l) (Some ch)
    | ch, Some prev -> ch = prev && check_stride (i+l) expected
  in
  let rec check_all_offsets offset =
      if offset = l then true
      else check_stride offset None && check_all_offsets (offset + 1)
  in
  check_all_offsets 0

let min_instructions s =
  let n = String.length s in
  let rec loop l =
    if l >= n || valid_period s l then l
    else loop (l + 1)
  in
  loop 1

let summe =
  inp
  |> List.fold_left (fun acc line -> acc + min_instructions line) 0

let () = Printf.printf "Answer is : %d\n" summe


(* ------------------------------ Part 2 ------------------------------*)
let inp_str =
  inp
  |> List.map String.trim
  |> String.concat ""
let ans = min_instructions inp_str

let () = Printf.printf "Answer is : %d\n" ans
