let selected_day = ref None

let args =
  [
    ( "--day",
      Arg.Int (fun day -> selected_day := Some day),
      "Specify the day to run" );
  ]

(* ----- *)

let run_day01 () =
  Printf.printf "\n--- Day 01 ---\n";
  ignore (Aoc2026.Day01.part1 ());
  ignore (Aoc2026.Day01.part2 ())

let run_day02 () =
  Printf.printf "\n--- Day 02 ---\n";
  ignore (Aoc2026.Day02.part1 ());
  ignore (Aoc2026.Day02.part2 ())

(* ----- *)

let implemented_days = [ (1, run_day01); (2, run_day02) ]

let run_single_day requested_day =
  match List.assoc_opt requested_day implemented_days with
  | Some day_func -> day_func ()
  | None ->
      Printf.printf "Day %d is not implemented yet!\n" requested_day;
      exit 1

let run_all_days () =
  List.iter (fun (_day, day_func) -> day_func ()) implemented_days

let parse_args () =
  let selected_day = ref None in

  let select_day day = selected_day := Some day in

  let reject_argument argument =
    raise (Arg.Bad ("Unexpected arg!: " ^ argument))
  in

  let options = [ ("--day", Arg.Int select_day, "Run the specified day") ] in

  Arg.parse options reject_argument "Usage: aoc2026 [--day NN]";
  !selected_day

let main () =
  let selection = parse_args () in

  Printf.printf "\n====================\n";
  Printf.printf "Advent of Code 2026!\n";

  match selection with
  | None -> run_all_days ()
  | Some day -> run_single_day day

let () = main ()
