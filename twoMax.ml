let two_max list =
  let rec find list max1 max2 =
    match list with
    | [] -> max1,max2
    | a :: xs -> 
        if a > max1 then 
          if max1 > max2 
            then find xs a max1 
            else find xs a max2
          else 
            if a > max2
              then find xs max1 a 
              else find xs max1 max2 
  in
  match list with
  | [] -> raise(Failure("List is empty"))
  | [a] -> raise(Failure("List has only one element."))
  | a :: b :: xs -> find xs a b;;
two_max [1; 2; 3; 4; 5];;
two_max [9; 1; 7; 3; 9; 5];;

