let diff_positions list1 list2 = 
  let rec aux lst1 lst2 pos diff res = 
    match (lst1,lst2) with
    | [], [] -> diff, List.rev res
    | x :: xs, y :: ys when x = y -> aux xs ys (pos+1) diff res
    | x :: xs, y :: ys -> aux xs ys (pos+1) (diff+1) ((x,y,pos) :: res) 
  in
  if List.length list1 = List.length list2 
  then aux list1 list2 0 0 []
  else invalid_arg("liste di lunghezza diversa");;

diff_positions ['a';'b';'c';'d'] ['a';'x';'c';'y'];;
(* - : int * (char * char * int) list = (2, [('b','x',1); ('d','y',3)]) *)

diff_positions [1;2;3] [1;2;3];;
(* - : int * (int * int * int) list = (0, []) *)

diff_positions [1;2;3] [4;5];;
(* Exception: Invalid_argument "liste di lunghezza diversa". *)
