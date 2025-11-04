let group_consecutive_sum list =
  let rec aux last count res = function
  | [] -> (last,last*count) :: res
  | x :: xs when x = last -> aux x (count+1) res xs
  | x :: xs -> aux x 1 ((last,last*count) :: res) xs
  in
  match list with 
  | [] -> []
  | x :: xs -> List.rev(aux x 1 [] xs);;

group_consecutive_sum [1;1;2;3;3;3;2;2;4];;
(* - : (int * int) list = [(1,2); (2,2); (3,9); (2,4); (4,4)] *)

group_consecutive_sum [5;5;5;5];;
(* - : (int * int) list = [(5,20)] *)

group_consecutive_sum [1;2;3];;
(* - : (int * int) list = [(1,1); (2,2); (3,3)] *)

group_consecutive_sum [];;
(* - : (int * int) list = [] *)
