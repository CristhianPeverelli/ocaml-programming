let sumElements list =
  let rec loop acc lastInt res = function
    | [] -> acc :: res
    | x :: xs when x = lastInt -> loop (acc+1) x res xs
    | x :: xs -> loop 1 x (acc :: res) xs in
  match list with 
  | [] -> raise(Failure("Empty list"))
  | x :: xs -> List.rev(loop 1 x [] xs);;
sumElements [1;1;2;2;2;3;3;1];;
sumElements [1];;
sumElements [];;