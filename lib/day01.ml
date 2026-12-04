let read_file () =
  let input = "input/day01.txt" in
  let lines = In_channel.with_open_text input In_channel.input_lines in
  lines

let line_count_hash_table lines =
  let hash_table = Hashtbl.create 1024 in
  List.iter
    (fun line ->
      match Hashtbl.find_opt hash_table line with
      | Some n -> Hashtbl.replace hash_table line (n + 1)
      | None -> Hashtbl.add hash_table line 1)
    lines;
  hash_table

let part1 () =
  let lines = read_file () in
  let hash_table = line_count_hash_table lines in

  let entries =
    hash_table |> Hashtbl.to_seq |> List.of_seq
    |> List.sort (fun a b -> compare (snd b) (snd a))
  in

  let result =
    entries |> List.take 3
    |> List.fold_left (fun acc entry -> acc * int_of_string (fst entry)) 1
  in

  Printf.printf "Part 1: %d\n" result;

  result

let part2 () =
  let lines = read_file () in
  let hash_table = line_count_hash_table lines in

  let entries =
    hash_table |> Hashtbl.to_seq |> List.of_seq
    |> List.sort (fun a b -> compare (snd a) (snd b))
  in

  let result =
    entries |> List.take 3
    |> List.fold_left (fun acc entry -> acc * int_of_string (fst entry)) 1
  in

  Printf.printf "Part 2: %d\n" result;

  result
