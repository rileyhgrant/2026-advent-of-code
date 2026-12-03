let input = "input/day01.txt"
let lines = In_channel.with_open_text input In_channel.input_lines
(**)

let first_line = List.hd lines
let hash_table = Hashtbl.create 1024

let () =
  lines
  |> List.iter (fun line ->
      match Hashtbl.find_opt hash_table line with
      | Some n -> Hashtbl.replace hash_table line (n + 1)
      | None -> Hashtbl.add hash_table line 1)

(* Part 1 *)
let entries =
  hash_table |> Hashtbl.to_seq |> List.of_seq
  |> List.sort (fun a b -> compare (snd b) (snd a))

let result =
  entries |> List.take 3
  |> List.fold_left (fun acc entry -> acc * int_of_string (fst entry)) 1

let () = Printf.printf "Part 1: %d\n" result

(* Part 2 *)
let entries =
  hash_table |> Hashtbl.to_seq |> List.of_seq
  |> List.sort (fun a b -> compare (snd a) (snd b))

let result =
  entries |> List.take 3
  |> List.fold_left (fun acc entry -> acc * int_of_string (fst entry)) 1

let () = Printf.printf "Part 2: %d\n" result
