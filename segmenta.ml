let segmenta f list = 
  let rec aux last_elem last_bool acc res = function
  | [] -> List.rev(List.rev(acc) :: res) 
  | x :: xs when x >= last_elem && last_bool = true -> if (f x = true)  
                                                      then aux x true (x :: acc) res xs
                                                      else aux x false [x] (List.rev(acc)::res) xs
  | x :: xs when x >= last_elem && last_bool = false ->  if (f x = false) 
                                                        then aux x false (x :: acc) res xs
                                                        else aux x true [x] (List.rev(acc)::res) xs
  | x :: xs -> aux x false [x] (List.rev(acc) ::res) xs
  in
  match list with 
  | [] -> []
  | x :: xs ->  if f x = true 
                then aux x true [x] [] xs  
                else aux x false [x] [] xs;;

let pari x = x mod 2 = 0;;

segmenta pari [2;4;6;1;3;8;10;7];;
(* → [[2;4;6]; [1;3]; [8;10]; [7]] *)

segmenta (fun x -> x > 0) [1;2;-3;-2;4;0;5;-1];;
(* → [[1;2]; [-3;-2]; [4;0;5]; [-1]] *)

segmenta (fun x -> x = 0) [0;0;1;2;0;3;0;0;0];;
(* → [[0;0]; [1;2]; [0]; [3]; [0;0;0]] *)

segmenta (fun x -> x > 0) [];;
(* → [] *)
