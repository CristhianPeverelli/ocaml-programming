let alkaline_earth_metals = [4;12;20;56;38;88];;
let rec high = function
    [] -> failwith "lista vuota"
    | [x] -> x
    | x :: xs -> let y = high xs in if x > y then x else y;;
high alkaline_earth_metals;;
let rec sort = function 
    [] -> []
    | x :: xs -> let smaller_sorted = sort (List.filter (fun y -> y <= x) xs) in
                  let bigger_sorted = sort (List.filter (fun y -> y > x) xs) in
                  smaller_sorted @ [x] @ bigger_sorted;;
sort alkaline_earth_metals;;


type element = {
  name: string;
  atomic_number: int;
}
let alkaline_earth_metals = [
  {name="berillio"; atomic_number=4};
  {name="magnesio"; atomic_number=12};
  {name="calcio"; atomic_number=20};
  {name="stronzio"; atomic_number=38};
  {name="bario"; atomic_number=56};
  {name="radio"; atomic_number=88};
];;
let noble_gases = [
  {name="elio"; atomic_number=2};
  {name="neon"; atomic_number=10};
  {name="argon"; atomic_number=18};
  {name="kripton"; atomic_number=36};
  {name="xenon"; atomic_number=54};
  {name="radon"; atomic_number=86};
];;
let rec sort = function 
    [] -> []
    | x :: xs -> let smaller_sorted = sort (List.filter (fun y -> y.name <= x.name) xs) in
                  let bigger_sorted = sort (List.filter (fun y -> y.name > x.name) xs) in
                  smaller_sorted @ [x] @ bigger_sorted;;
let merge_sort l1 l2 = sort (l1 @ l2);;
merge_sort alkaline_earth_metals noble_gases;;