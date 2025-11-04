let analizza list = 
  let rec aux tmp_length res_length last tmp res = function
  | [] -> if tmp_length > res_length then (tmp_length, List.rev(tmp)) else (res_length, List.rev(res))
  | x :: xs when x = (last+1) -> aux (tmp_length+1) res_length x (x::tmp) res xs
  | x :: xs ->  if tmp_length > res_length 
                then aux 1 tmp_length x [x] tmp xs
                else aux 1 res_length x [x] res xs
  in
  match list with 
  | [] -> (0,[])
  | x :: xs -> aux 1 0 x [x] [] xs;;

analizza [1; 2; 3; 2; 4; 5; 6; 1];;
(* → (3, [1;2;3]) *)

analizza [5; 4; 3; 2];;
(* → (1, [5]) *)

analizza [1; 2; 3; 4];;
(* → (4, [1;2;3;4]) *)

analizza [];;
(* → (0, []) *)
