

open Bst
open Rebuild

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

let h_alpha alpha n = int_of_float(floor (log (float_of_int n) /. log (1. /. alpha)));;


let sg_empty alpha =
  {
    alpha = alpha;
    tree = Bst.Empty;
    size = 0;
    max_size = 0;
  }


let sg_tree t =
  t.tree

let sg_max_size t =
  t.max_size

let sg_search t x =
    Bst.bst_search t.tree x

<<<<<<< HEAD

type 'a ins_result =
  | Done of 'a t_bst
  | Too_deep of 'a t_bst * int

let rec ins_aux alpha limit x t depth =
  match t with
  | Empty -> let n = Node(x, Empty, Empty) in if depth > limit then Too_deep(n, 1) else Done(n)
  | Node(v, g, d) -> if x < v then (
                    let res = ins_aux alpha limit x g (depth+1) in
                    match res with
                    | Done gg -> Done (Node(v, gg, d))
                    | Too_deep (gg, sg) -> 
                        let sd = bst_size d in
                        let s = sg + sd + 1 in
                        let t' = Node(v,gg,d) in 
                        if float_of_int sg > alpha *. float_of_int s then
                          Done(rebuild t')
                        else
                          Too_deep(t', s)
                    )
                    else if x > v then (
                      let res = ins_aux alpha limit x d (depth+1) in
                      match res with
                      | Done dd -> Done( Node(v, g, dd))
                      | Too_deep (dd, sd) ->
                        let sg = bst_size g in
                        let s = sg + sd + 1 in
                        let t' = Node(v, g, dd) in
                        if float_of_int sd > alpha *. float_of_int s then
                          Done(rebuild t')
                        else 
                          Too_deep(t', s)
                    )
                    else 
                      Done t
                    
              
let sg_insert x t =
  if bst_search (sg_tree t) x then t
  else
    let new_size = t.size + 1 in
    let limit = h_alpha t.alpha new_size in
    let new_tree = 
      match ins_aux t.alpha limit x (sg_tree t) 0 with
      | Done tr -> tr
      | Too_deep(tr, _) -> rebuild tr
    in
    {t with tree = new_tree; size = new_size}
;;


    
=======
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
>>>>>>> 12599537597885e107cd2f998fee13eaaaf93af5
