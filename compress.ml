let compress str = 
  let lst = str |> String.to_seq |> List.of_seq in 
  let rec find c = function
  | [] -> false 
  | (key,_) :: xs when key = c -> true 
  | _ :: xs -> find c xs 
  in
  let rec update c = function 
  | [] -> []
  | (key,count) :: xs when key = c -> (key,(count+1)) :: xs 
  | (key,count) :: xs -> (key,count) :: (update c xs)
  in
  let rec aux acc = function
  | [] -> acc 
  | x :: xs when find x acc -> aux (update x acc) xs
  | x :: xs -> aux ((x,1) :: acc) xs
  in 
  List.rev(aux [] lst);;
compress "aaabbccccd";;
(*: (char * int) list = [('a',3);('b',2);('c',4);('d',1)]*) 
