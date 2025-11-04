type 'a tree = 
  | Empty
  | Node of 'a * 'a tree * 'a tree

let sum_at_depth depth tree = 
  let rec aux act_depth = function
  | Empty -> 0
  | Node(value, left, right) when depth = act_depth -> value
  | Node(value, left, right) -> aux (act_depth+1) left + aux (act_depth+1) right  
  in
  aux 0 tree;;

let t = 
  Node(1,
    Node(2, Node(4, Empty, Empty), Node(5, Empty, Empty)),
    Node(3, Empty, Node(6, Empty, Empty))
  );;

sum_at_depth 0 t;;
(* - : int = 1 *)

sum_at_depth 1 t;;
(* - : int = 5 *)

sum_at_depth 2 t;;
(* - : int = 15 *)

sum_at_depth 3 t;;
(* - : int = 0 *)
