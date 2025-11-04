module type QUEUE = sig
  type 'a queue
  val empty : 'a queue
  val is_empty : 'a queue -> bool
  val enqueue : 'a -> 'a queue -> 'a queue
  val dequeue : 'a queue -> 'a queue
  val peek : 'a queue -> 'a option
end

module ListQueue : QUEUE = struct
  type 'a queue = 'a list 
  let empty = []
  let is_empty q = q = []
  let enqueue item q = q @ [item]
  let dequeue = function
    | [] -> []
    | x :: xs -> xs
  let peek = function
    | [] -> None 
    | x :: _ -> Some x
end

module Q = ListQueue;;

let q = Q.empty |> Q.enqueue 1 |> Q.enqueue 2 |> Q.enqueue 3;;
(* q = [1; 2; 3] *)

Q.peek q;;
(* - : int option = Some 1 *)

Q.dequeue q |> Q.peek;;
(* - : int option = Some 2 *)
