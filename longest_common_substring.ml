let longest_common_substring str1 str2 = 
  let l1 = List.of_seq (String.to_seq str1) in
  let l2 = List.of_seq (String.to_seq str2) in
  let rec aux lst1 lst2 start len res = 
    match (lst1, lst2) with
    | [], [] -> start,len
    | [], _::_ -> start,len
    | _::_, [] -> start,len
    | (x :: xs, y :: ys) when x = y -> aux xs ys start (len+1)  
    | (x :: xs, y :: ys) -> aux xs ys (start+len) 1
  in
  let s,l = aux l1 l2 0 0 in 
  l, String.sub str1 s l;;


longest_common_substring "ocaml" "camel";;
(* - : int * string = (3, "cam") *)

longest_common_substring "abcdef" "zabxy";;
(* - : int * string = (2, "ab") *)

longest_common_substring "hello" "world";;
(* - : int * string = (1, "o") *)

longest_common_substring "abc" "xyz";;
(* - : int * string = (0, "") *)
