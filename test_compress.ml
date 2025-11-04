open Compress  (* importa tutto dal modulo compress.ml *)

let () =
  (* test 1: stringa vuota *)
  assert (compress "" = []);

  (* test 2: carattere singolo *)
  assert (compress "a" = [('a',1)]);

  (* test 3: caso classico *)
  assert (compress "aaabbccccd" = [('a',3);('b',2);('c',4);('d',1)]);

  (* test 4: case sensitive *)
  assert (compress "aAaA" = [('a',2);('A',2)]);

  (* test 5: mississippi *)
  assert (compress "mississippi" = 
          [('m',1);('i',4);('s',4);('p',2)]);

  print_endline "✅ Tutti i test di Compress sono passati!"
