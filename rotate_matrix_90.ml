let rotate_matrix_90 matrix =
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
  let rev list =
    let rec aux acc = function
    | [] -> acc
    | x :: xs -> aux (x :: acc) xs
    in
    aux [] list
  in
  let rec aux = function
  | [] -> []
  | [] :: _ -> []
  | x ->  let col = get_first_column x in 
          let rest = remove_first_column x in 
          rev col :: aux rest
  in
  aux matrix;;


rotate_matrix_90 [[1;2;3];
                  [4;5;6];
                  [7;8;9]];;
(* - : int list list = [[7;4;1];
                        [8;5;2];
                        [9;6;3]] *)

rotate_matrix_90 [[1;2];
                  [3;4];
                  [5;6]];;
(* - : int list list = [[5;3;1];
                        [6;4;2]] *)

rotate_matrix_90 [[1;2;3;4]];;
(* - : int list list = [[1];
                        [2];
                        [3];
                        [4]] *)