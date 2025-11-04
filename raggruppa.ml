let raggruppa list = 
  let rec aux last_key acc res = function
  | [] -> (last_key,acc)::res
  | (key,value) :: xs when last_key = key -> aux key (value::acc) res xs  
  | (key,value ):: xs -> aux key [value] ((last_key,List.rev(acc))::res) xs
  in 
  match list with 
  | [] -> []
  | (key,value) :: xs -> List.rev(aux key [value] [] xs);; 

raggruppa [("a",1); ("a",2); ("b",3); ("b",4); ("b",5); ("a",6)];;
(* → [("a",[1;2]); ("b",[3;4;5]); ("a",[6])] *)

raggruppa [(1,"x"); (1,"y"); (2,"z"); (3,"a"); (3,"b")];;
(* → [(1,["x";"y"]); (2,["z"]); (3,["a";"b"])] *)

raggruppa [];;
(* → [] *)

raggruppa [("k",42)];;
(* → [("k",[42])] *)
