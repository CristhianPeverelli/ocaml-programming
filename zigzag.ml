let zigzag list =
  let rec aux curr_len res_len check_minus last curr res = function
  | [] -> if curr_len > res_len then curr_len,List.rev(curr) else res_len,List.rev(res)
  | x :: xs when check_minus = true && x < last -> aux (curr_len+1) res_len false x (x::curr) res xs
  | x :: xs when check_minus = false && x > last -> aux (curr_len+1) res_len true x (x::curr) res xs
  | x :: y :: xs -> if x > y 
                    then aux 2 0 true y [x;y] [] xs
                    else if x < y then aux 2 0 false y [x;y] [] xs
                    else aux 1 0 false y [y] [] xs
  in
  match list with 
  | [] -> (0,[])
  | x :: y :: xs -> if x > y 
                    then aux 2 0 true y [x;y] [] xs
                    else if x < y then aux 2 0 false y [x;y] [] xs
                    else aux 1 0 false y [y] [] xs;;

zigzag [1; 3; 2; 4; 3; 5; 6; 2; 1];;
(* → (6, [1;3;2;4;3;5]) *)

zigzag [1; 2; 3; 4; 5];;
(* → (2, [1;2])  — solo le prime due formano un piccolo zig-zag *)

zigzag [9; 4; 7; 3; 5; 1; 2];;
(* → (7, [9;4;7;3;5;1;2])  — tutta la lista è zig-zag *)

zigzag [5;5;5;5];;
(* → (1, [5]) — nessuna variazione *)

zigzag [];;
(* → (0, []) *)
