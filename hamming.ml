(* scrivere funzione hamming string, string -> int * (char * char) tale che date due stringhe calcola il numero di
   differenze tra i caratteri delle due stirnghe e le variazioni da effettuare nella prima per ottenere la seconda
   invalid_arg se stringhe non di uguale lunghezza*)

let hamming str1 str2 = 
  let rec loop tot res = function
  | 0 -> tot, res
  | k1 -> let k = k1 - 1 in 
          match str1.[k], str2.[k] with 
          | c1,c2 when c1 = c2 -> loop tot res k 
          | c1,c2 -> loop (tot+1) ((c1,c2)::res) k
  in
  let n = String.length str1 in
  if n != String.length str2 then failwith "argomenti non ok" else
  loop 0 [] n;;
hamming "ciao" "oaic";;
