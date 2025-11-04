let rec first_column = function
  | [] -> []
  | [] :: _ -> []
  | (x :: _) :: rows -> x :: first_column rows

let rec remove_first_column = function
  | [] -> []
  | [] :: _ -> []
  | (_ :: xs) :: rows -> xs :: remove_first_column rows

let rec transpose = function
  | [] -> []
  | [] :: _ -> []
  | m -> first_column m :: transpose (remove_first_column m)
;;

transpose [[1;2;3]; [4;5;6]; [7;8;9]];;
(* - : int list list = [[1;4;7]; [2;5;8]; [3;6;9]] *)

transpose [[1;2]; [3;4]; [5;6]];;
(* - : int list list = [[1;3;5]; [2;4;6]] *)

transpose [[1]; [2]; [3]];;
(* - : int list list = [[1;2;3]] *)

transpose [];;
(* - : int list list = [] *)

transpose [[1;2;3]];;
(* - : int list list = [[1]; [2]; [3]] *)