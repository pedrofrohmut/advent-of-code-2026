(*
  --- Day 3: Foggy Forest ---

  The train comes to a stop in a large, misty forest. The Elves are here for
  petrichor, and they need the highest quality petrichor possible. The best
  petrichor comes from natural forests, but the Elves are having trouble
  remembering whether this part of the forest is natural or artificial.

  The local afforestation protocols call for trees in artificial forests to be
  somewhat evenly spaced, causing them to sometimes appear in predictable
  arrangements. Even if the forest has been left unattended for a while, these
  predictable arrangements can sometimes still be detected.

  That's where you come in. The Elves hand you a map of all of the trees in the
  area (your puzzle input).

  The map is a grid where each position either contains a tree (#) or just ground
  (.). Your job is to count the number of times that four trees occur exactly at
  the four corners of a grid-aligned square.

  For example, each of these small maps contains one square:

  #...#
  .....
  .....
  .....
  #...#

  .#..#
  .....
  .....
  .#..#
  .....

  .....
  .....
  .##..
  .##..
  .....

  #.###
  .##.#
  ##.##
  .#.#.
  .##.#

  These maps each contain two squares:

  #..#
  .##.
  .##.
  #..#

  #...#
  .....
  ..#.#
  .....
  #.#.#

  #...#..
  .......
  ..#...#
  .......
  #...#..
  .......
  ..#...#

  .##..
  .##.#
  .....
  #.##.
  ..##.

  This map contains 5 squares (four small and one large):

  #.#.#
  .....
  #.#.#
  .....
  #.#.#

  This map contains 30 squares:

  #####
  #####
  #####
  #####
  #####

  Analyze your map of all the trees in the area. How many squares does the map
  contain?
 *)

open Printf

let array_of_string (src: string): char array =
  src |> String.to_seq |> Array.of_seq

let input_to_matrix (src: string): char array array =
  let splited = String.split_on_char '\n' src in

  let trimmed_lines =
    List.fold_left
       (fun acc curr ->
         let trimmed =  String.trim curr in
         if trimmed = "" then
           acc
         else
           trimmed :: acc
       ) [] splited
  in

  trimmed_lines |> List.rev |> Array.of_list |> Array.map (fun line -> array_of_string line)

let check_for_squares (init_row: int) (init_col: int) (mat: char array array): int =

  let curr_line = mat.(init_row) in

  let count = ref 0 in

  for i = init_col + 1 to Array.length curr_line - 1 do
    (* printf "Checking: mat[%d][%d]\n" row i; *)

    (* Check 2nd point *)
    if mat.(init_row).(i) = '#' then
      begin
        let distance = i - init_col in
        (* printf "First  point at [%d][%d]\n" row col; *)
        (* printf "Second point at [%d][%d] and distance: %d\n" row i distance; *)

        (* Check bounds first *)
        let r = init_row + distance and r_len = Array.length mat in
        let c = init_col + distance and c_len = Array.length curr_line in

        (* if r >= r_len || c >= c_len then *)
        (* printf "Out of bounds. Skipping...\n" *)

        (* Check if points 3 and 4 would be out of bounds *)
        if r < r_len && c < c_len then (

          (* Check 3rd point *)
          if mat.(init_row + distance).(init_col) = '#' then (
            (* printf "Third  point at [%d][%d]\n" r col; *)

            (* Check 4th point *)
            if mat.(init_row + distance).(init_col + distance) = '#' then (
              (* printf "Forth  point at [%d][%d]\n" r c; *)

              printf "Square found with points (1: [%d][%d]; 2: [%d][%d]; 3: [%d][%d]; 4: [%d][%d])\n"
                init_row                 init_col
                init_row                 (init_col + distance)
                (init_row + distance)    init_col
                (init_row + distance)    (init_col + distance);

              incr count (* Found 4 points then add to count *)
            )
          )
        )
      end
  done;

  !count

let count_squares (input: string): int =
  let mat = input_to_matrix input in

  let total_count = ref 0 in

  (*
    Iterate the matrix and check for squares for every '#' char.
    Do not iter last col and line. Squares cannot be made starting from last row and col
   *)
  for i = 0 to (Array.length mat) - 2 do
    for j = 0 to (Array.length mat.(i)) - 2 do

      let curr = mat.(i).(j) in

      (* printf " %c " curr; *)

      if curr <> '#' then () else (
        (* printf "'#' at row[%d] col[%d]\n" i j; *)

        let curr_count = check_for_squares i j mat in
        (* printf "Curr_count: %d\n" curr_count; *)

        total_count := !total_count + curr_count
      )

    done;

    (* printf "\n" *)
  done;

  !total_count

let run_1square_tests (): unit =
  let input1 = {|
    #...#
    .....
    .....
    .....
    #...#
  |} in
  let input2 = {|
    .#..#
    .....
    .....
    .#..#
    .....
  |} in
  let input3 = {|
    .....
    .....
    .##..
    .##..
    .....
  |} in
  let input4 = {|
    #.###
    .##.#
    ##.##
    .#.#.
    .##.#
  |} in

  let result1 = count_squares input1 in
  let result2 = count_squares input2 in
  let result3 = count_squares input3 in
  let result4 = count_squares input4 in

  let expected = 1 in

  printf "For input1 expected to found %d square(s), %d found.\n" expected result1;
  printf "For input2 expected to found %d square(s), %d found.\n" expected result2;
  printf "For input3 expected to found %d square(s), %d found.\n" expected result3;
  printf "For input4 expected to found %d square(s), %d found.\n" expected result4;

  ()

let run_2squares_tests (): unit =
  let input1 = {|
    #..#
    .##.
    .##.
    #..#
  |} in
  let input2 = {|
    #...#
    .....
    ..#.#
    .....
    #.#.#
  |} in
  let input3 = {|
    #...#..
    .......
    ..#...#
    .......
    #...#..
    .......
    ..#...#
  |} in
  let input4 = {|
    .##..
    .##.#
    .....
    #.##.
    ..##.
  |} in

  let expected = 2 in

  let result1 = count_squares input1 in
  let result2 = count_squares input2 in
  let result3 = count_squares input3 in
  let result4 = count_squares input4 in

  printf "For input1 expected to found %d squares, %d found.\n" expected result1;
  printf "For input2 expected to found %d squares, %d found.\n" expected result2;
  printf "For input3 expected to found %d squares, %d found.\n" expected result3;
  printf "For input4 expected to found %d squares, %d found.\n" expected result4;

  ()

let run_5squares_tests (): unit =
  let input1 = {|
    #.#.#
    .....
    #.#.#
    .....
    #.#.#
  |} in

  let expected = 5 in

  let result1 = count_squares input1 in

  printf "For input1 expected to found %d squares, %d found.\n" expected result1;

  ()

let run_30squares_tests (): unit =
  let input1 = {|
    #####
    #####
    #####
    #####
    #####
  |} in

  let expected = 30 in

  let result1 = count_squares input1 in

  printf "For input1 expected to found %d squares, %d found.\n" expected result1;

  ()

let run_tests (): unit =
  run_1square_tests ();
  run_2squares_tests ();
  run_5squares_tests ();
  run_30squares_tests ();
  ()

let main (): unit =
  let in_ch = open_in "input.txt" in
  let file_str = In_channel.input_all in_ch in
  close_in in_ch;

  let count = count_squares file_str in

  (* Part 1 answer *)
  printf "Count of square from input is %d\n" count
