(*

  Day 2

  The waypoints appear in a repeating pattern of six colors: red (r), orange (o),
  yellow (y), green (g), blue (b), and violet (v). The robot starts at a red
  waypoint. So, the first few waypoints look like this:

  Waypoints: roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv...

  1. Starting at a red waypoint, what distance would the program cause the robot
  to travel?

  * Some example that can be used as tests

  Here are a few more examples:

  A robot with program roygbv would travel a total distance of 11.
  A robot with program vbgyor would travel a total distance of 30.
  A robot with program vvvvvv would travel a total distance of 35.

*)

open Printf

(* cycle xs is the infinite sequence that consists of an infinite number of repetitions of the sequence xs.*)
let waypoints = "roygbv" |> String.to_seq |> Seq.cycle

let seq_hd xs =
  match Seq.uncons xs with
  | None -> None
  | Some (x, _) -> Some x

let seq_tl xs =
  match Seq.uncons xs with
  | None -> None
  | Some (_, xt) -> Some xt

let err_msg = "Error: unexpected end of waypoints"

let rec get_next_dist acc p ws =
  match Seq.uncons ws with
  | None -> failwith err_msg
  | Some (w, wt) ->
     if w = p then
       acc, ws
     else
       get_next_dist (acc + 1) p wt

let get_distance (program: string) (waypoints: char Seq.t): int =
  let rec loop acc ps ws =
    match ps with
    | [] -> acc
    | p :: pt ->
       match Seq.uncons ws with
       | None -> failwith err_msg
       | Some (_, wt) ->
          let dist_to_next, next_ws = get_next_dist 1 p wt in
          let new_acc = acc + dist_to_next in
          loop new_acc pt next_ws
  in

  let ps = program |> String.to_seq |> List.of_seq in
  loop 0 ps waypoints

let run_test1 (): unit =
  let program = "obbvb" in
  let expected = 16 in
  let result = get_distance program waypoints in
  printf "Program \"%s\" expected %d and got %d\n" program expected result

let run_tests (): unit =
  let program1 = "roygbv" and expected1 = 11 in
  let program2 = "vbgyor" and expected2 = 30 in
  let program3 = "vvvvvv" and expected3 = 35 in

  printf "Program \"%s\" expected travel is %d and got %d\n" program1 expected1 (get_distance program1 waypoints);
  printf "Program \"%s\" expected travel is %d and got %d\n" program2 expected2 (get_distance program2 waypoints);
  printf "Program \"%s\" expected travel is %d and got %d\n" program3 expected3 (get_distance program3 waypoints)

let run_part1 (): unit =
  let in_chan = open_in "input.txt" in
  let program = In_channel.input_line in_chan in

  if Option.is_none program then (
    print_endline "ERROR: Input is empty.";
    exit 1
  );

  let distance = get_distance (Option.get program) waypoints in

  printf "Answer 1: %s\n" (string_of_int distance)

let () =
  run_test1 ();
  run_tests ()
