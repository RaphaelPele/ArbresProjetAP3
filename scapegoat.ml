open Bst

type 'a t_scapegoat = {
  alpha : float;
  tree : 'a Bst.t_bst;
  size : int;
  max_size : int
}

let sg_alpha abr = 
  abr.alpha
;;

let sg_size abr = abr.size;;

let h_alpha abr = floor (log (float_of_int abr.size) /. log (1. /. abr.alpha));;

let rec sg_insert abr elt =
  match abr with
  | Empty -> Node(elt, Empty, Empty)
  | Node(v, g, d) -> if (elt < v) then Node(v, sg_insert g elt, d) else if (elt > v) then Node(v, g, sg_insert d elt) else abr