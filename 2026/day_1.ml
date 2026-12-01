
open Advent_of_code;;
let test = false
let data = get_input 2026 1

let day_1 (data: string list) =
    let data = List.map int_of_string data in
    let cnt = Hashtbl.create 10 in
    List.iter (
        fun s -> match Hashtbl.find_opt cnt s with | None -> Hashtbl.replace cnt s 1 | Some k -> Hashtbl.replace cnt s (k+1)  
    ) data;
    let l = ref [] in
    Hashtbl.iter (fun s k -> l := (k, s) :: !l) cnt;
    let l_sorted = List.sort (fun x y -> compare x y) !l in
    match l_sorted with
    | (_, x) :: (_, y) :: (_, z) :: _ -> x * y * z
    | _ -> failwith "trop court"

let test_data = [57;
57;
55;
57;
76;
78;
57;
45;
43;
78;
43;
76;
43;
78;
57;
45;
57;
76;
43;
43;
76] |> List.map string_of_int

let main () =
    let sol = if test then -1 else day_1 data in

    if sol > 0 then begin
        print_int sol; print_newline ();
        write_solution sol
    end	else if sol = 0 then
        print_endline "Solution found is zero...
"
    else
        print_endline "Test"

let _ = main ()