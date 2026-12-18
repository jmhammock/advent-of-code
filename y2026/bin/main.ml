type day = { ident : string; solver : (module Lib.Days.Day.S) }

let days =
  [
    { ident = "day1_1"; solver = (module Lib.Days.One_one) };
    { ident = "day1_2"; solver = (module Lib.Days.One_two) };
    { ident = "day2_1"; solver = (module Lib.Days.Two_one) };
    { ident = "day2_2"; solver = (module Lib.Days.Two_two) };
    { ident = "day3_1"; solver = (module Lib.Days.Three_one) };
  ]

let () =
  try
    let arg = Sys.argv.(1) in
    let day = List.find (fun x -> x.ident = arg) days in
    let module Solver = (val day.solver : Lib.Days.Day.S) in
    Solver.solve ()
  with Failure msg -> print_endline msg
