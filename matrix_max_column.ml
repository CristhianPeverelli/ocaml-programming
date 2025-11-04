let matrix_max_by_column matrix = 
  let rec get_first_column = function
  | [] -> []
  | [] :: _ -> []
  | (x :: xs) :: rest -> x :: get_first_column rest
  in
  let rec remove_first_column = function
  | [] -> []
  | [] :: _ -> []
  | (x :: xs) :: rest -> xs :: remove_first_column rest
  in
  let rec max = function
  | [] -> failwith "Empty list"
  | [x] -> x
  | x :: xs ->  let m = max xs in 
                if x > m then x else m 
  in  
  let rec aux = function 
  | [] -> []
  | [] :: _ -> []
  | x ->  let col = get_first_column x in
          let rest = remove_first_column x in
          (max col) :: (aux rest)
  in
  aux matrix;;

matrix_max_by_column [[1;2;3];
                      [4;5;6];
                      [7;8;9]];;
(* - : int list = [7;8;9] *)

matrix_max_by_column [[5;1;3];
                      [2;9;4];
                      [0;6;8]];;
(* - : int list = [5;9;8] *)

matrix_max_by_column [[-1;-2;-3];
                      [-5;-1;-4]];;
(* - : int list = [-1;-1;-3] *)