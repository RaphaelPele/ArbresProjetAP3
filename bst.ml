type 'a t_bst = Empty | Node of 'a * 'a t_bst * 'a t_bst


let rec bst_size(abr : 'a t_bst) : int = 
  match abr with
  | Empty -> 0
  | Node(v,g,d) -> 1 + bst_size(g) + bst_size(d)
;;

let rec bst_height(abr : 'a t_bst) : int =
  match abr with
  | Empty -> -1
  | Node(_,g,d) -> 1 + max (bst_height(g)) (bst_height(d))
;;

let rec bst_to_string f abr =
  match abr with
  | Empty -> "."
  | Node (v, Empty, Empty) -> f v
  | Node (v, g, d) -> "(" ^ bst_to_string f g ^ " " ^ f v ^ " " ^ bst_to_string f d ^ ")"
;;

let rec bst_search abr elt  =
  match abr with
  | Empty -> false
  | Node(v, g, d) -> if (v = elt) then true else if (elt < v) then bst_search g elt else bst_search d elt
;;


let rec bst_insert abr elt =
  match abr with
  | Empty -> Node(elt, Empty, Empty)
  | Node(v, g, d) -> if (elt = v) then abr else if (elt < v) then Node(v, bst_insert g elt, d) else Node(v, g, bst_insert d elt)
;;


let rec minAbr abr =
  match abr with
  | Empty -> failwith "arbre vide"
  | Node(v, Empty, _) -> v
  | Node(_,g,_) -> minAbr g
;;

let rec bst_delete abr elt =
  match abr with
  | Empty -> Empty
  | Node(v, g, d) ->  if (elt < v) then Node(v, bst_delete g elt, d) 
                      else if (elt > v) then Node(v, g, bst_delete d elt) 
                      else if g = Empty then d
                      else if d = Empty then g
                      else let m = minAbr d in Node(m, g, bst_delete d m)
;;


let rec infixe abr = 
  match abr with
  | Empty -> []
  | Node(v, g, d) -> infixe g @ [v] @ infixe d
;;

let rec est_strict_croissante l = 
  match l with
  | [] -> true
  | [_] -> true
  | x :: y :: reste -> x < y && est_strict_croissante (y :: reste)
;;


let bst_valid abr = est_strict_croissante (infixe abr) ;;