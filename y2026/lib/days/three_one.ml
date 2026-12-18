type 'a nonempty = ( :: ) of 'a * 'a list

let read () = Util.read_lines "input/day-three.txt"
let string_to_list s = s |> String.to_seq |> List.of_seq
let matrix_of_list l = l |> ListLabels.map ~f:string_to_list
let cols_of_row col char = (col, char)
let cols_with_trees (_, char) = char = '#'
let coords_of_row row (col, _) = (row, col)
let col_of_tree row = row |> ListLabels.map ~f:(fun (col, _) -> col)

let trees_of_matrix row =
  row |> ListLabels.mapi ~f:cols_of_row |> ListLabels.filter ~f:cols_with_trees

let rec top_edge_of_row i row ~acc =
  match row with
  | [] -> acc
  | _ :: [] -> acc
  | h :: t ->
      let acc = ListLabels.map ~f:(fun x -> (i, (h, x))) t @ acc in
      top_edge_of_row i t ~acc

let squares_of_edges acc edge ~edges =
  let row, (left, right) = edge in
  let gap = right - left in
  let found =
    edges
    |> ListLabels.filter ~f:(fun (i, (l, r)) ->
        i = gap + row && l = left && r == right)
    |> ListLabels.length
  in
  acc + found

let solve () =
  let trees = read () |> matrix_of_list |> ListLabels.map ~f:trees_of_matrix in
  let top_edges =
    trees
    |> ListLabels.map ~f:col_of_tree
    |> ListLabels.mapi ~f:(top_edge_of_row ~acc:[])
    |> ListLabels.concat
  in
  let squares =
    top_edges
    |> ListLabels.fold_left ~init:0 ~f:(squares_of_edges ~edges:top_edges)
  in
  print_endline (string_of_int squares)
