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

  --- Part Two ---

  As you're finishing your analysis, one of the Elves points out that the local
  afforestation protocols don't actually require that the trees be planted in a
  grid-aligned way. The resulting squares might be rotated!

  Your job is once again to count squares, but now, you'll need to include squares
  at any rotation. For example, these maps each contain one square:

  #...#  0;0 0;4 4;0 4;4
  .....
  .....
  .....
  #...#

  .#...  0;1 1;4 3;0 4;3
  ....#
  .....
  #....
  ...#.

  ..#..
  .....
  #...#
  .....
  ..#..

  ....#..
  .......
  #......
  .......
  ......#
  .......
  ..#....

  These maps each contain 6 squares (four small squares, a medium square, and a
  large square):

  #..#..#
  .......
  .......
  #..#..#
  .......
  .......
  #..#..#

  ..#....
  ....#..
  .#....#
  ...#...
  #....#.
  ..#....
  ....#..

  This map contains 5 squares:

  #.###
  .##.#
  ##.##
  .#.#.
  .##.#

  This map contains 196 squares:

  #######
  #######
  #######
  #######
  #######
  #######
  #######

  Analyze your map again. Allowing for rotated squares, how many squares does the
  map contain?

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

(*
let old_check_for_squares (init_row: int) (init_col: int) (mat: char array array): int =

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
 *)

(*
  1. Define a search matrix
  To avoid counting the squares more than once the search matrix limits where
  the second point can be found.

  * The hard limits are

  sch_mat_row => point_row && sch_mat_row < N

  sch_mat_col > point_col && sch_mat_col < bounds

  Point 1 here is y: 1; x: 2 -> rotation <= 2 for the 1st point is the value of x.
  So the matrix would have rows 1 to (1 + rotation) and the cols would be between
  4 and row bounds.

  Search Matrix: 1;3 1;6 3;4 3;6
  ....... ....... .......
  ..#.#.. ...#... ..#XXXX
  ....... ..#.#.. ...XXXX
  ..#.#.. ...#... ...XXXX
  ....... ....... ...XXXX
  ....... ....... ...XXXX
  ....... ....... ...XXXX
  ....... ....... ...XXXX

  * 2 points change the x by n and the other will change the y by n so the search
  matrix can be reduced even more with this info.

  * The 1st point only changes x in n. So you can look in the rows <= n
  (ignoring prev rows in this case)

  * The relation between the 1st and 2nd is that the 2nd changes Y the same N
  that 1st changes in X. If 1st goes 0;0 to 0;1 -> 2nd 0;4 to 1;4

  2. Look for 2nd point in the search matrix
  3. When and if a 2nd point is found calculate the square rotation and distance
  4. With the square rotation and distance calculate where 3rd and 4th points
  should be
  5. Check if 3rd and 4th are out of bounds
  6. Check if 3rd and 4th have the character '#'. If yes increment the count
 *)
let count_squares_for_point (point_row: int) (point_col: int) (mat: char array array): int =
  let count = ref 0 in

  let sch_mat_init_row = point_row in
  let sch_mat_init_col = point_col + 1 in
  let sch_mat_limit_row = (Array.length mat) - 1 in
  let sch_mat_limit_col = (Array.length mat.(0)) - 1 in (* Assume the matrix rows to have the same length *)

  (* Iter the search matrix *)
  for row = sch_mat_init_row to sch_mat_limit_row do
    for col = sch_mat_init_col to sch_mat_limit_col do

      (* printf "SchMat [%d][%d] = %c\t" row col mat.(row).(col) *)

      if mat.(row).(col) = '#' then
        (* printf "SchMat [%d][%d] = %c\t" row col mat.(row).(col) *)

        let x2 = col in
        let y2 = row in
        let second = mat.(y2).(x2) in (* Second point incr its row as the square rotates *)

        (* You can use the second point to get the rotation since without rotation
           it would be in the same row as the first point *)
        let rotation = row - point_row in (* Negative are outside the search matrix here *)

        let row_distance = row - point_row in
        let col_distance = col - point_col in
        let distance = row_distance + col_distance in

        printf "Distance %d; Rotation %d\n" distance rotation;

      (*   (\* TODO: Check for out of bounds in 3rd and 4th *\) *)

        (* 3rd *)
        (* let x3 = col - rotation in *)
        (* let y3 = (row + distance) - rotation in *)

        let x3 = point_col - rotation in
        let y3 = (point_row + distance) - rotation in

        (* let x4 = (point_col + distance) - rotation in *)
        (* let original_x4 = point_col - rotation in *)
        let x4 = point_col + distance - (2 * rotation) in
        let y4 = point_row + distance in

        (* let third = mat.(y3).(x3) in (\* it may fail and need bounds check before it *\) *)

        printf "Square found with points (1: [%d][%d]; 2: [%d][%d]; 3: [%d][%d]; 4: [%d][%d])\n"
          point_row point_col
          y2 x2
          y3 x3
          y4 x4


      (*   if is_in_bounds x3 y3 mat && third = '#' then *)

      (*     (\* 4th *\) *)
      (*     let x4 = (col + distance) - rotation in *)
      (*     let y4 = row + distance in *)
      (*     let forth = mat.(y4).(x4) in (\* may need check bounds before like 3rd *\) *)

      (*     if is_in_bounds x4 y4 mat && forth = '#' then *)
      (*       incr count *)

    done;
    (* printf "\n" *)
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
        printf "'#' at row[%d] col[%d]\n" i j;

        let curr_count = count_squares_for_point i j mat in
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

let run_1square_rotation_tests (): unit =
  let _input1 = {|
    #...#
    .....
    .....
    .....
    #...#
  |} in
  let _input2 = {|
    .#...
    ....#
    .....
    #....
    ...#.
  |} in
  let _input3 = {|
    ..#..
    .....
    #...#
    .....
    ..#..
  |} in
  let _input4 = {|
    ....#..
    .......
    #......
    .......
    ......#
    .......
    ..#....
  |} in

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
