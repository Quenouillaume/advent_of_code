
open Advent_of_code;;
let test = false
let data = get_input 2025 12


let rec list_split = function
    | [] -> []
    | [s] -> if s = "" then [[]] else [[s]]
    | s :: q -> let r = list_split q in
        match r, s with 
        | l :: ls, "" -> [] :: l :: ls
        | l :: ls, _  -> (s :: l) :: ls
        | _ -> failwith "snh"

let parse_area (s: string) =
    let dims :: nums :: [] = String.split_on_char ':' s in
    let dims = 
        dims |> String.split_on_char 'x' |> List.map int_of_string
    in let n :: m :: [] = dims in
    let nums = String.trim nums |> String.split_on_char ' ' |> List.map int_of_string
    in (n, m, nums)

let parse data =
    let areas::presents = data |> list_split |> List.rev in
    let presents = List.map (List.tl) presents |> List.rev |>  Array.of_list in
    let areas = List.map parse_area areas in
    presents, areas 

let is_feasible presents n m nums =
    let total_presents = List.fold_left (+) 0 nums in
    if (n/3) * (m/3) >= total_presents then begin
        Printf.printf "Area %dx%d trivial\n" n m;
        true
    end else begin
        Printf.printf "Area %dx%d NON-trivial\n" n m;
        false
    end 

let day_12 (data: string list) =
    let presents, areas = data |> parse in
    List.filter (fun (n, m, nums) -> is_feasible presents n m nums) areas
    |> List.length

     

let main () =
    let sol = if test then -1 else day_12 data in

    if sol > 0 then begin
        print_int sol; print_newline ();
        write_solution sol
    end	else if sol = 0 then
        print_endline "Solution found is zero...
"
    else
        print_endline "Test"

let _ = main ()