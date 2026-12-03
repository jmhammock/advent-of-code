(* problem at https://adventofcode.com/2026/day/1 *)

module IntMap = Map.Make (Int)

let read () = Util.read_lines "input/day-one.txt"

let rec iter ~lines ~(acc : int IntMap.t) =
  match lines with
  | [] -> acc
  | h :: t ->
      let n = int_of_string h in
      let acc =
        IntMap.update n (function None -> Some 1 | Some c -> Some (c + 1)) acc
      in
      iter ~lines:t ~acc

let solve () =
  let lines = read () in
  let m = IntMap.empty in
  let ans =
    iter ~lines ~acc:m |> IntMap.bindings
    |> List.sort (fun (_, v1) (_, v2) -> compare v1 v2)
    |> List.filteri (fun i _ -> i < 3)
    |> List.map (fun (k, _) -> k)
    |> List.fold_left ( * ) 1
  in
  print_endline (string_of_int ans)
