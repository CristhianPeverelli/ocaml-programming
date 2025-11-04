type 'a tree = 
  | Empty
  | Node of 'a * 'a tree * 'a tree

let deepest_path_with_sum tree = 
  let rec aux acc_sum acc_values acc_length = function
  | Empty ->  List.rev(acc_values), acc_sum 
  | Node(value, left, right) -> let values1,sum1 = aux (acc_sum + value) (value :: acc_values) (acc_length+1) left in
                                let values2,sum2 = aux (acc_sum + value) (value :: acc_values) (acc_length+1) right in 
                                if List.length values1 > List.length values2
                                then values1,sum1 
                                else  if List.length values1 = List.length values2
                                      then 
                                        if sum1 > sum2 
                                        then values1,sum1 
                                        else values2,sum2 
                                      else values2,sum2
  in
  aux 0 [] 0 tree;;

let t =
  Node(1,
    Node(2,
      Node(4, Empty, Empty),
      Node(5, Empty, Empty)
    ),
    Node(3,
      Empty,
      Node(6,
        Node(7, Empty, Empty),
        Empty
      )
    )
  );;

deepest_path_with_sum t;;
(* - : int list * int = ([1; 3; 6; 7], 17) *)
