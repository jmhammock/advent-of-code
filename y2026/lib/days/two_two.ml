(* problem at https://adventofcode.com/2026/day/2 *)

let read () = Util.read_chars "input/day-two.txt"

let get_index char =
  [ 'r'; 'o'; 'y'; 'g'; 'b' ]
  |> ListLabels.find_index ~f:(fun x -> x = char)
  |> Option.value ~default:5

let sort v1 v2 =
  match (v1 = 0, v2 = 0) with
  | true, true -> 0
  | true, false -> -1
  | false, true -> 1
  | false, false -> v2 - v1

let fold_map acc int =
  let v =
    if acc = int then 6
    else if acc < int then int - acc
    else 6 - Int.abs (int - acc)
  in
  (int, v)

let solve () =
  let _, ints =
    read ()
    |> ListLabels.map ~f:(fun x -> get_index x)
    |> ListLabels.sort ~cmp:sort
    |> ListLabels.fold_left_map ~f:fold_map ~init:0
  in
  let ans = ListLabels.fold_left ~f:( + ) ~init:0 ints in
  print_endline (string_of_int ans)
