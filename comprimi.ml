let comprimi f list =
  let rev list = 
    let rec loop acc = function 
    | [] -> acc 
    | x :: xs -> loop (x::acc) xs
    in loop [] list 
  in
  let rec aux last count res = function
  | [] -> (last,count) :: res
  | x :: xs when f last x = true -> aux x (count+1) res xs 
  | x :: xs -> aux x 1 ((last,count)::res) xs
  in
  match list with 
  | [] -> []
  | [x] -> [(x,1)]
  | x :: y :: xs -> if f x y = true 
                    then rev(aux y 2 [] xs)
                    else rev(aux y 1 [(x,1)] xs);;

comprimi (=) [1;1;1;2;3;3;2;2;2;2;1];;
(* → [(1,3); (2,1); (3,2); (2,4); (1,1)] *)

comprimi (fun a b -> String.lowercase_ascii a = String.lowercase_ascii b)
         ["a";"A";"b";"B";"B";"c"];;
(* → [("a",2); ("b",3); ("c",1)] *)

comprimi (=) [];;
(* → [] *)

comprimi (=) [42];;
(* → [(42,1)] *)
