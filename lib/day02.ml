type color_map = R | O | Y | G | B | V

let read_file () =
  let input = "input/day02.txt" in
  let lines = In_channel.with_open_text input In_channel.input_lines in
  lines

let turn_input_into_ints () =
  let lines = read_file () in
  let input_as_ints =
    lines |> List.hd |> String.to_seq |> List.of_seq
    |> List.map Char.uppercase_ascii
    |> List.map (fun c ->
        match c with
        | 'R' -> 0
        | 'O' -> 1
        | 'Y' -> 2
        | 'G' -> 3
        | 'B' -> 4
        | 'V' -> 5
        | _ -> failwith "Unknown color!")
  in
  input_as_ints

let part1 () =
  let int_input = turn_input_into_ints () in
  let result =
    int_input
    |> List.fold_left
         (fun (curr, total) next ->
           let distance = if curr = next then 6 else (next - curr + 6) mod 6 in
           (next, total + distance))
         (0, 0)
  in

  Printf.printf "Part 1: %d\n" (snd result);
  snd result

let part2 () =
  let int_input = turn_input_into_ints () in
  let result =
    int_input
    |> List.map (fun c -> if c = 0 then 6 else c)
    |> List.sort (fun a b -> compare b a)
    |> List.map (fun c -> if c = 6 then 0 else c)
    |> List.fold_left
         (fun (curr, total) next ->
           let distance = if curr = next then 6 else (next - curr + 6) mod 6 in
           (next, total + distance))
         (0, 0)
  in

  Printf.printf "Part 2: %d\n" (snd result);
  snd result
