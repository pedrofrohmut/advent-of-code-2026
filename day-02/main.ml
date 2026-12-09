(*

  --- Day 2: Fulminating Farmland ---

  You ride the train to its first stop: a large farm surrounded by fields. The
  Elves explain that you're not actually here for anything the farm grows;
  apparently, this farm also collects thunder from passing storms. This explains
  the surprisingly rumbly crates being loaded onto the train.

  In an attempt to distance yourself from the noise, you take a walk and explore
  some of the farm. After a few minutes, you come across some Elves tinkering with
  an interesting-looking robot.

  From a brief conversation, you learn that the robot's job is to follow a long
  series of colorful waypoints, automatically watering, fertilizing, and weeding
  as it travels. The Elves are trying to figure out how far the robot's current
  program will take it.

  The waypoints appear in a repeating pattern of six colors: red (r), orange (o),
  yellow (y), green (g), blue (b), and violet (v). The robot starts at a red
  waypoint. So, the first few waypoints look like this:

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv...

  The robot has a program (your puzzle input) which tells it which color of
  waypoint to go to next. The robot always goes to the very next waypoint of the
  indicated color. So, if the robot were at a red waypoint, an instruction of o
  would cause it to travel a distance of 1 (to the waypoint directly in front of
  it), while an instruction of r would cause it to travel a distance of 6 before
  it found the next red waypoint.

  For example, using ^ to mark the robot's current position, suppose the robot had
  a program of obbvb:

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv ^ initial robot position

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv ^ robot travels distance 1 to
  next orange waypoint

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv ^ robot travels distance 3 to
  next blue waypoint

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv ^ robot travels distance 6 to
  next blue waypoint

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv ^ robot travels distance 1 to
  next violet waypoint

  roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv ^ robot travels distance 5 to
  next blue waypoint

  After these instructions, the robot has traveled a total distance of 16.

  Here are a few more examples:

  A robot with program roygbv would travel a total distance of 11.  A robot
  with program vbgyor would travel a total distance of 30.  A robot with
  program vvvvvv would travel a total distance of 35.

  However, the robot's actual program is much longer. Starting at a red waypoint,
  what distance would the program cause the robot to travel?

  Your puzzle answer was 3681.

  The first half of this puzzle is complete! It provides one gold star:

  * --- Part Two ---

  Unfortunately, you've confirmed the Elves' suspicions: this program simply won't
  take the robot far enough.

  The Elves would just give the robot a longer program, but some of the keys on
  their keyboard are broken, so they can't type the letters they need. The only
  thing they can do is rearrange the colors in the existing program.

  However, they do know a trick for making the robot travel long
  distances. Whenever the robot is about to move, it should always get the
  instruction that would cause it to move the furthest. So, if the robot is at an
  orange waypoint, it would be best if the robot's next instruction were o (for
  distance 6); if there aren't any o instructions left, the next-best instruction
  would be r (for distance 5), and so on.

  So, your job is to rearrange the colors in the robot's program so that each
  color causes the robot to move as far as possible. For example, suppose the
  robot had an initial program of rybryb:

  The robot starts at a red waypoint.  The first instruction in the rearranged
  program could be r (distance 6), y (distance 2), or b (distance 4), so the
  first instruction should be r.  The next instruction could again be r
  (distance 6), y (distance 2), or b (distance 4), so the next instruction
  should be r.  Next, there are no more r instructions left to use; the
  options are y (distance 2) or b (distance 4). So, the next instruction
  should be b.  Now, the options are b (distance 6) or y (distance 4), so the
  next instruction should again be b.  Finally, the only instructions left are
  all y, so the last two instructions will both be y (distance 4, then
  distance 6).

  So, the program rybryb could be rearranged into rrbbyy, giving a total distance
  of 32.

  Here are a few more examples:

  The program vrvbvg could be rearranged into rvvvbg, a total distance of 33.
  The program groovyyoyo could be rearranged for a total distance of 55.  The
  program roygbvroygbvroygbv could be rearranged for a total distance of 103.

  Use the Elves' trick to rearrange the instructions in the program. Starting at a
  red waypoint, what distance would the rearranged program cause the robot to
  travel?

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

let sort_program program =
  let program = program |> String.to_seq |> List.of_seq in

  let weigthed =
    List.map (
        fun ch ->
          match ch with
          | 'r' -> ('r', 6)
          | 'v' -> ('v', 5)
          | 'b' -> ('b', 4)
          | 'g' -> ('g', 3)
          | 'y' -> ('y', 2)
          | 'o' -> ('o', 1)
      ) program
  in

  let sorted = List.sort (fun (_, a) (_, b) -> b - a) weigthed in

  (* Back to string *)
  sorted |> List.map (fun (ch, _) -> ch) |> List.to_seq |> String.of_seq

let run_test1 (): unit =
  let program = "obbvb" in
  let expected = 16 in
  let result = get_distance program waypoints in
  printf "Program \"%s\" expected %d and got %d\n" program expected result

let run_tests_part1 (): unit =
  let program1 = "roygbv" and expected1 = 11 in
  let program2 = "vbgyor" and expected2 = 30 in
  let program3 = "vvvvvv" and expected3 = 35 in

  printf "Program \"%s\" expected travel is %d and got %d\n" program1 expected1 (get_distance program1 waypoints);
  printf "Program \"%s\" expected travel is %d and got %d\n" program2 expected2 (get_distance program2 waypoints);
  printf "Program \"%s\" expected travel is %d and got %d\n" program3 expected3 (get_distance program3 waypoints)

let run_tests_part2 (): unit =
  let program1 = "rybryb"             and expected1 = "rrbbyy" in
  let program2 = "vrvbvg"             and expected2 = "rvvvbg" in
  let program3 = "groovyyoyo"         and expected3 = "rvgyyyoooo" in
  let program4 = "roygbvroygbvroygbv" and expected4 = "rrrvvvbbbgggyyyooo"in

  let rearranged1 = sort_program program1 in
  let rearranged2 = sort_program program2 in
  let rearranged3 = sort_program program3 in
  let rearranged4 = sort_program program4 in

  printf "Expected program \"%s\" to be rearranged to \"%s\" and got \"%s\"\n" program1 expected1 rearranged1;
  printf "Expected program \"%s\" to be rearranged to \"%s\" and got \"%s\"\n" program2 expected2 rearranged2;
  printf "Expected program \"%s\" to be rearranged to \"%s\" and got \"%s\"\n" program3 expected3 rearranged3;
  printf "Expected program \"%s\" to be rearranged to \"%s\" and got \"%s\"\n" program4 expected4 rearranged4;

  let expected_distance1 = 32  and result_distance1 = get_distance rearranged1 waypoints in
  let expected_distance2 = 33  and result_distance2 = get_distance rearranged2 waypoints in
  let expected_distance3 = 55  and result_distance3 = get_distance rearranged3 waypoints in
  let expected_distance4 = 103 and result_distance4 = get_distance rearranged4 waypoints in

  printf "Expected program \"%s\" distance to be %d and got %d\n" program1 expected_distance1 result_distance1;
  printf "Expected program \"%s\" distance to be %d and got %d\n" program2 expected_distance2 result_distance2;
  printf "Expected program \"%s\" distance to be %d and got %d\n" program3 expected_distance3 result_distance3;
  printf "Expected program \"%s\" distance to be %d and got %d\n" program4 expected_distance4 result_distance4

let run (): unit =
  let in_chan = open_in "input.txt" in
  let program = In_channel.input_line in_chan in

  if Option.is_none program then (
    print_endline "ERROR: Input is empty.";
    exit 1
  );

  let program = Option.get program in
  let distance = get_distance program waypoints in

  printf "Answer 1: %d\n" distance;

  let rearranged_program = sort_program program in
  let rearranged_distance = get_distance rearranged_program waypoints in

  printf "Answer 2: %d\n" rearranged_distance

let () =
  run_test1 ();
  run_tests_part1 ();
  run_tests_part2 ()
