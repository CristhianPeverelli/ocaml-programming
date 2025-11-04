let pi_grezzo = 3.14;;
let circonferenza r = 2. *. pi_grezzo *. r;;
circonferenza 2.;;

let assoluto x = 
    if x > 0 then x
    else x * -1;;
assoluto 1;;

let rec somma n = 
    if n > 0 then n + somma(n-1)
    else 0;;
somma 5;;

let max3 a b c =
    if a > b then 
        if a > c then a 
        else c 
    else if b > c then b
    else c;;
max3 4 6 2;;

let segno x = 
    if x > 0 then "positivo"
    else if x < 0 then "negativo"
    else "zero";;
segno 0;;

(* parte 2*)

let rec lunghezza ls = 
    match ls with
    | [] -> 0
    | x :: xs -> 1 + lunghezza xs;;
lunghezza [1;2;3];;

let rec somma ls =
    match ls with
    | [] -> 0
    | x :: xs -> x + somma xs;;
somma [1;2;3];;

let rec doppia_lista ls = 
    match ls with 
    | [] -> []
    | x :: xs -> (x*2) :: doppia_lista xs;;
doppia_lista [1;2;3];;

let rec contiene x ls = 
    match ls with 
    | [] -> false 
    | y :: ys -> if x = y then true else contiene x ys;; 
contiene 3 [1;2;3;4];;   (* true *)
contiene 5 [1;2;3;4];;   (* false *)

let rec concatena l1 l2 = 
    match l1 with
    | [] -> l2
    | x :: xs -> x :: concatena xs l2;;
concatena [1;2] [3;4];;  (* restituisce [1;2;3;4] *)

(* parte tre *)
type punto3d = {x : float; y : float; z : float};;
let distanza_origine3d p = sqrt(p.x ** 2. +. p.y ** 2. +. p.z ** 2.);;
distanza_origine3d {x=2.; y=2.; z=2.};;

type vettore = {dx : float; dy : float};;
let somma_vettori v1 v2 = {dx=v1.dx+.v2.dx; dy=v1.dy+.v2.dy};;

type direzione = Nord | Sud | Est | Ovest;;
let direzione_opposta d = 
    match d with 
    | Nord -> Sud
    | Sud -> Nord
    | Est -> Ovest
    | Ovest -> Est;;
direzione_opposta Nord;;

type figura = 
    | Quadrato of float 
    | Rettangolo of float * float
    | Triangolo of float * float;; 

let perimetro f = 
    match f with
    | Quadrato l -> l *. 4.
    | Rettangolo (b,h) -> 2. *. (b *. h)
    | Triangolo (b,h) -> (b *. h) /. 2.;;
perimetro (Quadrato 2.);;

let descrivi_forma f = 
    match f with 
    | Quadrato l -> "Quadrato di lato " ^ string_of_float l
    | Rettangolo (b,h) -> "Rettangolo di base " ^ string_of_float b ^ " e altezza " ^ string_of_float h
    | Triangolo (b,h) -> "Triangolo di base " ^ string_of_float b ^ " e altezza " ^ string_of_float h;;
descrivi_forma (Quadrato 2.);;


(* parte quattro *)
let somma_moduli lst = List.fold_left (fun acc z -> if z < 0 then (z * -1 + acc) else z + acc ) 0 lst;;
somma_moduli [1;2;3;4;5];;

let quadrati_pari lst = List.map (fun z -> (z * z)) (List.filter (fun y -> y mod 2 = 0) lst);;
quadrati_pari [1;2;3;4;5];;

let conta_positivi lst = List.fold_left (fun acc z -> if z > 0 then acc + 1 else acc ) 0 lst;;
conta_positivi [1;2;3;4;5;-4;-3];;

let lunghezze lst = List.map (fun x -> String.length x) lst;;
lunghezze ["ciao"; "a"; "tutti"];;

let processa lst = 
    List.fold_left (fun acc z -> z + acc) 0 (List.filter (fun y -> y > 10) (List.map (fun x -> x * 3) lst));;
processa [1;5;10;20];;

(* parte quinta *)
module Punto3D = struct 
    type t = {x: float; y: float; z:float}
    let crea x y z = {x;y;z}
    let distanza p1 p2 = sqrt ( (p1.x -. p2.x) ** 2. +. (p1.y -. p2.y) ** 2. +. (p1.z -. p2.z) ** 2.)
end;;

module type ARITMETICA = sig 
    type t
    val zero : t 
    val uno : t
    val somma : t -> t -> t 
    val moltiplica : t -> t -> t 
end;; 

module Interi : ARITMETICA = struct 
    type t = int
    let zero = 0
    let uno = 1 
    let somma a b = a + b
    let moltiplica a b = a * b
end;;

module Float : ARITMETICA = struct
    type t = float
    let zero = 0.
    let uno = 1.
    let somma a b = a +. b
    let moltiplica a b = a *. b 
end;;


module type ORDERED = sig 
    type t
    val compare : t -> t
end;;

module IntStack = struct 
    let empty = []
    let push x s = x :: s
    let pop = function
        | [] -> failwith "Stack vuoto"
        | _ :: xs -> xs 
    let top = function
        | [] -> failwith "Stack vuoto"
        | x :: _ -> x 
    let is_empty= function
        | [] -> true 
        | _ -> false
end;;

let s = IntStack.push 3 (IntStack.push 2 IntStack.empty);;
IntStack.top s;; 

module Stack = struct 
    type 'a t = 'a list 
    let empty = []
    let push x s = x :: s
    let pop = function
        | [] -> failwith "Stack vuoto"
        | _ :: xs -> xs 
    let top = function
        | [] -> failwith "Stack vuoto"
        | x :: _ -> x 
    let is_empty= function
        | [] -> true 
        | _ -> false
end;;

let gS = Stack.push "ciao" Stack.empty;;
Stack.top gS;;

module type STACK = sig 
    type 'a t 
    val empty : 'a t 
    val push : 'a -> 'a t -> 'a t
    val pop : 'a t -> 'a t 
    val top : 'a t -> 'acc
    val is_empty : 'a t -> bool 
end;;

module Stack : STACK = struct 
    type 'a t = 'a list 
    let empty = []
    let push x s = x :: s 
    
