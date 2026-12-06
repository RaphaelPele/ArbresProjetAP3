open Bst
open Rebuild
open Scapegoat

let () = print_endline "Tests ajouts"
let a =
  let alpha = 0.6 in
  let a = sg_empty alpha in

  let a = sg_insert a 10 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 20 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 30 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 40 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 50 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 60 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 70 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);

  let a = sg_insert a 80 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (bst_height (sg_tree a) <= h_alpha alpha (sg_size a) + 1);
  a

let () = 
print_newline ();
print_endline "Tests suppression"
                  
let () =
  let a = sg_delete a 10 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (sg_alpha a *. (float_of_int (sg_max_size a)) <= (float_of_int(sg_size a)) && sg_size a <= sg_max_size a);

  let a = sg_delete a 80 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (sg_alpha a *. (float_of_int (sg_max_size a)) <= (float_of_int(sg_size a)) && sg_size a <= sg_max_size a);

  let a = sg_delete a 20 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (sg_alpha a *. (float_of_int (sg_max_size a)) <= (float_of_int(sg_size a)) && sg_size a <= sg_max_size a);

  let a = sg_delete a 70 in
  print_endline (bst_to_string string_of_int (sg_tree a));
  assert (bst_valid (sg_tree a));
  assert (bst_size (sg_tree a) = sg_size a);
  assert (sg_alpha a *. (float_of_int (sg_max_size a)) <= (float_of_int(sg_size a)) && sg_size a <= sg_max_size a)