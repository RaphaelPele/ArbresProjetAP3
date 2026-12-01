type 'a t_bst = Empty | Node of 'a * 'a t_bst * 'a t_bst

(**Pour les complextiés, n désigne la taille de l'arbre et h sa profondeur*)

(** bst_size a une complexité en temps O(n) 
    et une complexité en espace O(h)
*)
val bst_size : 'a t_bst -> int

(** bst_height a une complexité en temps O(n)
    et une complexité en espace O(h)
*)
val bst_height : 'a t_bst -> int

(**bst_search a une complexité dans le pire des cas en temps O(h) et dans le meilleur des cas O(1)
   et une complexité en espace O(1)
*)
val bst_search : 'a t_bst -> 'a -> bool

(**bst_insert a une complexité en temps O(h)
   et une complexité en espace O(h)
*)
val bst_insert : 'a t_bst -> 'a -> 'a t_bst

(**bst_delete a une complexité en temps O(h)
   et une complexité en espace O(h)
*)
val bst_delete : 'a t_bst -> 'a -> 'a t_bst

(**bst_valid a une complexité en temps O(n²)
    et en espace O(n²)*)
val bst_valid : 'a t_bst -> bool

(**bst_to_string a une complexité en temps O(n²)
et en espace O(n²)*)
val bst_to_string : ('a -> string) -> 'a t_bst -> string