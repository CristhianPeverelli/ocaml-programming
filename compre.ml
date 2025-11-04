let compress str = 
  let seq = List.of_seq (String.to_seq str) in 
  let rec loop rip curr_c new_str seq = 
    match seq with 
    | a :: b :: xs -> if a = curr_c 
      then loop (rip+1) curr_c new_str (b::xs) 
      else if rip >= 3 
      then loop 0 b (new_str ^ ((String.make 1 b) ^ (string_of_int rip))) (b::xs)
      else loop 0 b new_str (b::xs)
    | _ -> new_str in
  loop 0 (List.hd seq) String.empty seq;;
compress "aaabbbc";