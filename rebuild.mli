val flatten : 'a Bst.t_bst -> 'a list
val flatten_acc : 'a Bst.t_bst -> 'a list -> 'a list
val flatten_iter : 'a Bst.t_bst -> 'a list
val build : int -> 'a list -> 'a Bst.t_bst * 'a list
val rebuild : 'a Bst.t_bst -> 'a Bst.t_bst
