module type CHIAVE = sig 
  type t 
  val compare : t -> t -> int 
end;;

module type Archivio (K : CHIAVE) = sig
  type chiave = K.t
  type 'v t
  val vuoto : 'v t
  val aggiungi : chiave -> 'v -> 'v t -> 'v t
  val rimuovi : chiave -> 'v t -> 'v t
  val cerca : chiave -> 'v t -> 'v option
  val tutti : 'v t -> (chiave * 'v) list
end;;
