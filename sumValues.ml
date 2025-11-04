let sumvalues list = 
  let rec loop acc res lst = 
    match lst with 
    | [] -> 
        if acc = 0 then res 
        else acc :: res
    | x :: xs when x = 0 -> 
        if acc = 0 then loop 0 res xs 
        else loop 0 (acc :: res) xs  
    | x :: xs -> loop (acc+x) res xs
  in  
  match list with 
  | [] -> raise(Failure("List is empty"))
  | [a] -> raise(Failure("List has only one element."))
  | _ -> List.rev(loop 0 [] list);;
sumvalues [1; 2; 3; 0; 4; 5; 0; 0; 6; 6];;
