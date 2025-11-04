module StringMap = Map.Make(String);;

let read_counts path =
  let file = open_in path in
  let rec loop acc =
    match input_line file with 
    | line -> 
        let count =
          match StringMap.find_opt line acc with 
          | None -> 1
          | Some n -> n + 1
        in 
        loop (StringMap.add line count acc)
    | exception End_of_file -> 
        close_in file;
        acc 
  in
  loop StringMap.empty;;

let mappa = read_counts "testo.txt";;
StringMap.to_list mappa;;