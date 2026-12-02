type day = {
  ident : string;
  file_name : string;
  solver : (module Lib.Days.Day.S);
}

let days =
  [
    {
      ident = "day1_1";
      file_name = "input/day-one.txt";
      solver = (module Lib.Days.One_one);
    };
    {
      ident = "day1_2";
      file_name = "input/day-one.txt";
      solver = (module Lib.Days.One_two);
    };
  ]

let () =
  try
    let arg = Sys.argv.(1) in
    let day = List.find (fun x -> x.ident = arg) days in
    let lines = Lib.Util.read_lines day.file_name in
    let module Solver = (val day.solver : Lib.Days.Day.S) in
    Solver.solve lines
  with Failure msg -> print_endline msg
