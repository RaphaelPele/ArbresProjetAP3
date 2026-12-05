
open Bst
open List

let rec flatten t = match t with
| Empty -> []
| Node (v , g , d ) -> flatten g @ [ v ] @ flatten d


(*exercice 5.2*)
let rec flatten_acc t acc = match t with 
| Empty -> acc
| Node (v , g , d ) ->
  let l_droite = flatten_acc d acc  in
  let l_racine_droite = v::l_droite in 
  flatten_acc g l_racine_droite;;

(*exercice 5.3(a)*)
(* les valeur rentre en tête de la droite vers la gauche on fait donc un 
parcours infixe (dans notre fonction on concatene par la droite ::)
l'ordre d'insertion est donc bien 6, 4, 3, 2, 1
ce qui correspond bien a un parcour infixe*)

(*exercice 5.3(b)*)
let right_path t p =
  let a = ref t
  and p1 = ref p in
  while !a <> Empty do

    p1:= !a :: !p1;

    match !a with 
    | Node(_,_,d)-> a:= d 
    | Empty -> ()
  done;
  !p1


(*exercice 5.3(c)*)
let flatten_iter t =
  let p = ref (right_path t [])
  and acc = ref [] in
  while !p <> [] do
    match !p with
    | Node (v, g, _) :: reste ->
         acc := v:: !acc ;
         p:= right_path g reste
    | _ -> ()
  done;
  !acc




let rec build len ab_lst =
  if len <= 0 then (Empty, ab_lst)
  else
    let sous_g = (len-1) / 2 in
    let sous_d = (len -1) - sous_g in
    let (g, l1) = build sous_g ab_lst in
    match l1 with
    | [] -> failwith "liste trop courte"
    | v :: l2 -> let (d, reste) = build sous_d l2 in (Node(v, g, d), reste)



let rec check_h_balanced ab =
  match ab with
  | Empty -> (true, 0)
  | Node(_, g, d) -> let (ok_g, tg) = check_h_balanced g in
                     let (ok_d, td) = check_h_balanced d in
                     let ok = (ok_g && ok_d && abs(tg - td) <= 1) in
                     let taille = td + tg + 1 in
                     (ok, taille)


let rebuild abr = 
  let ab_list = flatten_acc abr [] in
  let size = length ab_list in
  let res = build size ab_list in
  match res with
  | (abr, lst) -> abr
;;


        