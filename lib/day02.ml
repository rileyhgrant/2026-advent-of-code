type color_map = R | O | Y | G | B | V

let read_file () =
  let input = "input/day02.txt" in
  let lines = In_channel.with_open_text input In_channel.input_lines in
  lines

let part1 () =
  let lines = read_file () in
  let thing =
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
    |> List.fold_left
         (fun (curr, total) next ->
           let distance = if curr = next then 6 else (next - curr + 6) mod 6 in
           (next, total + distance))
         (0, 0)
  in

  Printf.printf "Part 1: %d\n" (snd thing);
  snd thing
