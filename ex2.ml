type temperature = {
  scale : string;
  value : float;
};;

(* Convert any temperature to Celsius as intermediate step *)
let to_celsius temp = 
  match temp.scale with
  | "celsius" -> temp.value
  | "fahrenheit" -> (temp.value -. 32.0) *. (5.0 /. 9.0)
  | "kelvin" -> temp.value -. 273.15
  | "rankine" -> (temp.value -. 491.67) *. (5.0 /. 9.0)
  | "delisle" -> 100.0 -. (temp.value *. (2.0 /. 3.0))
  | "newton" -> temp.value *. (100.0 /. 33.0)
  | "reaumur" -> temp.value *. (5.0 /. 4.0)
  | "romer" -> (temp.value -. 7.5) *. (40.0 /. 21.0)
  | _ -> failwith "Invalid scale";;

(* Convert Celsius to any other scale *)
let from_celsius celsius scale =
  match scale with
  | "celsius" -> celsius
  | "fahrenheit" -> (celsius *. (9.0 /. 5.0)) +. 32.0
  | "kelvin" -> celsius +. 273.15
  | "rankine" -> (celsius +. 273.15) *. (9.0 /. 5.0)
  | "delisle" -> (100.0 -. celsius) *. (3.0 /. 2.0)
  | "newton" -> celsius *. (33.0 /. 100.0)
  | "reaumur" -> celsius *. (4.0 /. 5.0)
  | "romer" -> celsius *. (21.0 /. 40.0) +. 7.5
  | _ -> failwith "Invalid scale";;

let scales = ["celsius"; "fahrenheit"; "kelvin"; "rankine"; 
              "delisle"; "newton"; "reaumur"; "romer"];;

let conversion_table value =
  let celsius = value in
  List.map (fun scale -> 
    (scale, from_celsius celsius scale)
  ) scales;;

let convert temp =
  let celsius = to_celsius temp in
  List.filter (fun (scale, _) -> scale <> temp.scale) 
    (List.map (fun scale -> 
      (scale, from_celsius celsius scale)
    ) scales);;

let test1 = conversion_table 100.0;; 
let test2 = convert {scale="fahrenheit"; value=212.0};; 

let print_conversion_pair (scale, value) =
  Printf.printf "%10s: %.2f\n" scale value;;

let print_conversions conversions =
  List.iter print_conversion_pair conversions;;

Printf.printf "Converting 100 Celsius to all scales:\n";;
print_conversions test1;;

Printf.printf "\nConverting 212 Fahrenheit to all scales:\n";;
print_conversions test2;;