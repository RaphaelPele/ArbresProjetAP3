

open Bst

type 'a t_scapegoat =
{ alpha : float ;
(* le parametre alpha , fixe *)
tree : 'a Bst . t_bst ; (* l ’ arbre de recherche *)
size : int ;
(* nombre de noeuds de tree *)
max_size : int }
(* maximum atteint par size depuis la derniere
reconstruction totale ( ou la creation ) *)




let sg_alpha abr = 
  abr.alpha
;;

let sg_size abr = abr.size;;

let h_alpha abr = floor (log (float_of_int abr.size) /. log (1. /. abr.alpha));;

let rec sg_insert abr elt =
  match abr with
  | Empty -> Node(elt, Empty, Empty)

  | Node(v, g, d) -> if (elt < v) then Node(v, sg_insert g elt, d) else if (elt > v) then Node(v, g, sg_insert d elt) else abr




let sg_empty alpha =
  {
    alpha = alpha;
    tree = Bst.Empty;
    size = 0;
    max_size = 0;
  }


let sg_tree t =
  t.tree

;;
  


let sg_max_size t =
  t.max_size
;;

let sg_search t x =
    Bst.bst_search t.tree x

let needs_rebuild alpha size max_size =
  float_of_int size < alpha *. float_of_int max_size

let sg_delete t x =
  if not (sg_search t x) then
    t
  else
    let new_tree = Bst.bst_delete t.tree x in
    let new_size = t.size - 1 in
    if needs_rebuild t.alpha new_size t.max_size then
      {
        t with
        tree = Rebuild.rebuild new_tree;
        size = new_size;
        max_size = new_size;
      }
    else
      {
        t with
        tree = new_tree;
        size = new_size;
      }
