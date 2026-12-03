(* problem at https://adventofcode.com/2026/day/2 *)

module CharMap = Map.Make (Char)

let read () = Util.read_chars "input/day-two.txt"

let find_dist ~waypoints ~curr ~next =
  let curr_pos = CharMap.find curr waypoints in
  let next_pos = CharMap.find next waypoints in
  if curr_pos < next_pos then next_pos - curr_pos
  else 6 - Int.abs (next_pos - curr_pos)

let rec iter program ~waypoints ~acc =
  match program with
  | [] -> acc
  | _ :: [] -> acc (* single element *)
  | h :: t ->
      let dist = find_dist ~waypoints ~curr:h ~next:(List.hd t) in
      iter t ~waypoints ~acc:(acc + dist)

let solve () =
  let waypoints =
    [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ]
    |> List.mapi (fun i c -> (c, i))
    |> CharMap.of_list
  in
  let ans = 'r' :: read () |> iter ~waypoints ~acc:0 in
  print_endline (string_of_int ans)
