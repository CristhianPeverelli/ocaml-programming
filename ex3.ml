let zeroes n m = 
    Array.init n (fun _ -> 
      Array.init m (fun _ -> 0));;
zeroes 3 4;;
let identity n = 
    Array.init n (fun i -> 
      Array.init n (fun j -> if i = j then 1 else 0));;
identity 3;;
let init n =
    Array.init n (fun i ->
      Array.init n (fun j -> i + j));;
init 3;;
let transpose a = 
    let n = Array.length a in
    let m = Array.length a.(0) in
    Array.init m (fun j -> 
      Array.init n (fun i -> a.(i).(j)));;
transpose [| [|1;2;3|]; [|4;5;6|] |];;
let plus a b = 
    let n = Array.length a in
    let m = Array.length b.(0) in
    Array.init n (fun i -> 
      Array.init m (fun j -> a.(i).(j) + b.(i).(j)));;
plus [| [|1;2;3|]; [|4;5;6|] |] [| [|0;0;0|]; [|1;1;1|] |];;
let multiply a b =
    let rows_a = Array.length a in
    let cols_a = if rows_a = 0 then 0 else Array.length a.(0) in
    let rows_b = Array.length b in
    let cols_b = if rows_b = 0 then 0 else Array.length b.(0) in
    if cols_a <> rows_b then invalid_arg "multiply: dimension mismatch";
    Array.init rows_a (fun i ->
      Array.init cols_b (fun j ->
        let acc = ref 0 in
        for k = 0 to cols_a - 1 do
          acc := !acc + a.(i).(k) * b.(k).(j)
        done;
        !acc));;
multiply [| [|1;2;3|]; [|4;5;6|] |] [| [|1;4|]; [|2;5|]; [|3;6|] |];;
