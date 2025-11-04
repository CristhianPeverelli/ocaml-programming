let doppio x = x * 2;;
doppio 7;;
let lista = [1;2;3;4;7];;
let rec lunghezza = function 
    [] -> 0
    | _ :: xs -> 1 + lunghezza xs;;
lunghezza lista;;
let rec ultimo = function
    [] -> failwith "lista vuota"
  | [x] -> x
  | _::xs -> ultimo xs;;
ultimo lista;;


let rec somma = function
    [] -> 0
    | x :: xs -> x + somma xs;;
somma lista;;
let rec reverse = function
    [] -> []
    | x :: xs -> reverse xs @ [x];;
reverse lista;;
let rec raddoppia = function
    [] -> []
    | x :: xs -> 2 * x :: raddoppia xs;;
raddoppia lista;;

let rec max = function
    [] -> failwith "lista vuota"
    | [x] -> x
    | x :: xs -> let y = max xs in if x > y then x else y;;
max lista;;

let rec concat = function
    [] -> ""
    | x :: xs ->  x ^ concat xs;;
concat ["ciao";"come";"stai"];;

let rec map f = function
    [] -> []
    | x :: xs -> f x :: map f xs;;
map (fun x -> x * 3) lista;;

let rec filter pred = function
    [] -> []
    | x :: xs -> if pred x then x :: filter pred xs else filter pred xs;; 
filter (fun x -> x mod 3 = 0) lista;;


