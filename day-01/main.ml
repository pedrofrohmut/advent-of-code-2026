(*

  Day 1

  Part 1 - What do you get if you multiply together the three IDs which appear most often?

  Part 2 - What do you get if you multiply together the three IDs which appear least often?

*)

open Printf

let count_ids (ids: int list): (int * int) list =

  let rec get_count_and_remaining (target_id, n) acc ids =
    match ids with
    | [] -> (target_id, n), acc
    | curr_id :: ids_tail ->
       if curr_id = target_id then
         get_count_and_remaining (target_id, (n + 1)) acc ids_tail
       else
         get_count_and_remaining (target_id, n) (curr_id :: acc) ids_tail
  in

  let rec loop acc ids =
    match ids with
    | [] -> acc
    | id :: _ ->
       let counted, remaining_ids = get_count_and_remaining (id, 0) [] ids in
       loop (counted :: acc) remaining_ids
  in

  loop [] ids

let run () =
  (* Read from file *)
  let file = "input.txt" in
  let in_chan = open_in file in
  let lines = In_channel.input_lines in_chan in
  let ids = List.map (fun line -> int_of_string line) lines in

  (* Count ids *)
  let counted_ids = count_ids ids in

  (* Get Part 1 answer from the counted ids *)
  let answer1 =
    counted_ids
    |> List.sort (fun (a_id, a_n) (b_id, b_n) -> b_n - a_n)
    |> List.take 3
    |> List.fold_left (fun acc (id, _) -> acc * id) 1
  in

  printf "Answer 1: %d\n" answer1;

  (* Get Part 2 answer from the counted ids *)
  let answer2 =
    counted_ids
    |> List.sort (fun (a_id, a_n) (b_id, b_n) -> a_n - b_n)
    |> List.take 3
    |> List.fold_left (fun acc (id, _) -> acc * id) 1
  in

  printf "Answer 2: %d\n" answer2

let () = run ()
