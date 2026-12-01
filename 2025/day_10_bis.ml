(* debug () "Début\n";; *)

(* utils *)
let sum = List.fold_left (+) 0

let tdata1 = String.split_on_char '\n'
"[##..] (0) (1) (1,2) (0,3) {18,13,5,13}"

let tdata0 = String.split_on_char '\n'
"[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}"

let tdata7 = String.split_on_char '\n'
"[.#......#.] (2,9) (3,5,6,7,8) (0,7,8,9) (4) (0,2,3) (2,3,4,5,6,7,8,9) (1,2,3,7) (1,8) (0,2,5,6,9) (0,1,2,3,5,6,7) {3,0,3,3,1,0,0,0,0,0}"

let tdata2 =
String.split_on_char '\n'
"[.#......#.] (2,9) (3,5,6,7,8) (0,7,8,9) (4) (0,2,3) (2,3,4,5,6,7,8,9) (1,2,3,7) (1,8) (0,2,5,6,9) (0,1,2,3,5,6,7) {59,48,81,71,11,42,42,70,42,42}
[##.#] (0,1,3) (1,3) (1,2,3) (0,1,2) {28,47,29,27}
[#.#.] (0,2) (2,3) (1,2) (0,1) {24,149,156,7}
[..##..#..] (0,4,8) (1,4,8) (1,2,3,5,7,8) (3,4,6,7) (1,2,4,6,7) (0,5,6,7,8) (0,1,3,6,7,8) (0,1,4,5,7) {31,52,25,41,41,43,43,71,52}
[.#...#.#] (1,2,3,4,7) (1,2,4,7) (3,4,5) (0,1,2,3,5,6,7) (0,1,2,3,4,6,7) (1,5,7) {32,58,48,50,52,42,32,58}"

(** PARSER **)
let parse_ligne (s: string) =
    let obj::[rest] = String.split_on_char ']' s in
    let buts::[volts] = String.split_on_char '{' rest in
    let buts = 
        buts |> String.split_on_char ' ' |> List.tl
        |> List.rev |> List.tl |> List.rev 
        |> List.map (fun s -> String.sub s 1 (String.length s-2))
        |> List.map (String.split_on_char ',')
        |> List.map (List.map int_of_string)
        |> List.sort (fun b b' -> compare (List.length b') (List.length b))
    in
    let volts = 
        String.sub volts 0 (String.length volts-1)
        |> String.split_on_char ','
        |> List.map (int_of_string)
    in 

    Array.of_list buts, Array.of_list volts  

(** SOLVER **)
exception FOUND



let find_optimal_voltage (counters_per_button: int list array) (volts_target: int array) : int array option =
	let n = Array.length counters_per_button in
	let p = Array.length volts_target in
	(* buts.(i) = couple (a, b) with b list of counters and a a boolean indicating if button
	   is currently active *)
	let buts = Array.map (fun b -> (false, b)) counters_per_button in

	(* indeps: list of pairs (j, j') s.t. j < j' and no button can activate both j and j' *)
	let indeps = 
        List.init p (fun j -> 
                List.init p (Fun.id) 
                |> List.filter (fun j' -> Array.for_all (fun b -> not (List.mem j b && List.mem j' b)) counters_per_button) 
                |> List.map (fun j' -> (min j j', max j j'))
        )
        |> List.concat
        |> List.sort_uniq compare
    in
    Printf.printf "Independents: "; 
    List.iter (fun (j, j') -> Printf.printf "(%d, %d) " j j') indeps; 
    Printf.printf "\n"; flush stdout;


	(* activators.(j) = list of buttons that activate counter j *)
	let activators = Array.make p [] in
	Array.iteri (fun i (_,b) -> List.iter (fun j -> activators.(j) <- i :: activators.(j)) b) buts;
	let n_activators = Array.map (List.length) activators in

	Array.iteri (fun j acs -> ();
			(* tdebug () "Activators of %d: " j; *)
			(* List.iter (debug () "%d ") acs; *)
			(* debug () "\n";  *)
		)
		activators;

	(* volts.(j) = current voltage of counter j *)
	let volts = Array.copy volts_target in
	let total_voltage = ref (List.fold_left (+) 0 (Array.to_list volts_target)) in

	
	(* current solution being built *)
	let sol = Array.make n 0 in
	let curr_val = ref 0 in
	(* best solution ever *)
	let best_sol = ref None in
	let bound1 = (sum (Array.to_list volts_target)+1) in
	let bound2 = 1 + (bound1-1) / (buts |> Array.to_list |> List.map snd |> List.map List.length |> List.fold_left min (Array.length volts)) in
	let best_val = ref (min bound1 bound2) in

	(* singles = list of couples (i, k') where button i needs to be pressed k times  *)
	let singles = ref [] in

	(* links: pairs of counters (i, i') such that voltage of i must be <= voltage of i' *)
	let links = (
	    let res = ref [] in
	    for i = 0 to p-1 do
	        for i' = 0 to p-1 do
	            if i <> i' && activators.(i) <> [] && List.for_all (Fun.flip List.mem activators.(i')) activators.(i) then begin
	                res := (i, i') :: !res;	                
	            end
	        done
	    done;
	    !res
		)
	in
	Printf.printf "Links: "; 
    List.iter (fun (j, j') -> Printf.printf "(%d, %d) " j j') links; 
    Printf.printf "\n"; flush stdout;



	(* all buttons < ri0 are irrelevant *)
	let ri0 = ref 0 in

	let decr_activators j =
		n_activators.(j) <- n_activators.(j) - 1;
		if n_activators.(j) = 1 then begin
			let a = activators.(j) |> List.filter (fun i -> fst buts.(i)) in
			assert (List.length a = 1);
			singles := (List.hd a, volts.(j)) :: !singles
		end
	in

	let incr_activators j =
		n_activators.(j) <- n_activators.(j) + 1;
		if n_activators.(j) = 2 then begin
			singles := List.filter (fun (i, _) -> List.mem i activators.(j)) !singles;
		end
	in

	let deactivate_button i = if i >= !ri0 && fst buts.(i) then begin
			(* tdebug () "Deactivating button %d\n" i; *)
			List.iter decr_activators (snd buts.(i));
			buts.(i) <- (false, snd buts.(i));
			(* tdebug () "Done Deactivating button %d\n" i; *)
	end in

	let activate_button i = if i >= !ri0 && not (fst buts.(i)) then begin
		assert (!ri0 <= i && i < n);

		(* tdebug () "Activating button %d\n" i; *)
			List.iter incr_activators (snd buts.(i));
		buts.(i) <- (true, snd buts.(i))
	end in

	(* add v to volts.(j), and remove new irrelevant buttons  *)
	let add_voltage j v =
		(* tdebug () "Adding %d to counter %d\n" v j; *)
		let new_voltage = volts.(j) + v in
		assert (0 <= new_voltage && new_voltage <= volts_target.(j));
		(* If counter is zero'd, deactivate all activators *)
		if v < 0 && new_voltage = 0 then begin
			List.iter (deactivate_button) activators.(j);
		end else if v > 0 && volts.(j) = 0 then begin
			List.iter (activate_button) activators.(j)
		end;
		volts.(j) <- new_voltage;
		(* tdebug () "Done Adding %d to counter %d\n" v j; *)
	in

	(* press button i k times, and update state of counters *)
	let press_button i k =
		(* tdebug () "Pressing button %d %d time(s)\n"i k; *)
		if not (!ri0 <= i && i < n) then begin 
			Printf.printf "Erreur: %d %d x %d\n" !ri0 i k;
		end;
		assert (sol.(i) = 0);
		assert (fst buts.(i));
		sol.(i) <- k;
		curr_val := !curr_val + k;
		let b = snd buts.(i) in
        total_voltage := !total_voltage - k * List.length b;
        List.iter (fun j -> begin 
            add_voltage j (-k);
        end) b
	in
	(* cancel k presses of button i *)
	let unpress_button i k =
		(* tdebug () "Unpressing button %d %d time(s)\n" i k; *)
		assert (!ri0 <= i && i < n);
		assert (sol.(i) = k);
		sol.(i) <- 0;
		curr_val := !curr_val - k;
		let b = snd buts.(i) in
        total_voltage := !total_voltage + k * List.length b;
        List.iter (fun j -> begin 
            add_voltage j (k);
        end) b
	in

	for i = 0 to n-1 do
		activate_button i
	done;

	(* Build initial singles list *)
	Array.iteri (fun j a -> if List.length a = 1 then singles := (List.hd a, volts_target.(j)) :: !singles) activators;
	(* debug () "Singles: ";  *)
	(* List.iter (fun (i, k) ->debug () "(%d x %d) " i k) !singles; *)
	(* debug () "\n"; *)

	(* assert solution is correct *)
	let check () =
		assert (Array.length sol = n);
		let check_volts = Array.make p 0 in
		Array.iteri (fun i b -> List.iter (fun j -> check_volts.(j) <- check_volts.(j) + sol.(i)) b) counters_per_button;
		assert (check_volts = volts_target)
	in
	(* commit current solution *)
	let commit () =
		check ();
		assert (curr_val < best_val);
		(* debug () "Curr solution: ";  *)
		(* Array.iter (debug () "%d ") sol; *)
		(* debug () "\n"; *)
		best_sol := Some (Array.copy sol);
		best_val := !curr_val
	in

	(* Find a solution to reduce current voltage to 0, using only buttons ri0 to n-1.
	   Raise exception FOUND if a tight solution is found *)
	let rec solve () : unit =
		if curr_val >= best_val then () else
		let i0 = !ri0 in
		if !total_voltage = 0 then begin
			commit ()
		end else let _ = 0 in
		if i0 >= n then () else begin
		(* Skip inactive buttons *)
		if not (fst buts.(i0)) then begin
			incr ri0;
			solve();
			decr ri0;
		end else

	    (* Stop if largest button is too small to beat best score *)
    	let butt_size = List.length (snd buts.(!ri0)) in
	    let lower_bound = (!total_voltage-1) / butt_size + 1 + !curr_val in
    	if (lower_bound > !best_val) then begin
	     ()
    	end else 

    	(* Stop if beating best val would require more presses
		   than 2 indep counters *)
		if List.exists (fun (i, i') -> !curr_val + volts.(i) + volts.(i') >= !best_val) indeps then begin
    	    ()
	    end else

	    (* Stop if a non zero'd counter cannot be activated *)
	    if Array.exists2 (fun v na -> v > 0 && na = 0) volts n_activators then begin
	    	()
	    end else

    	(* Stop searching if a counter i only has activators of size >= A
       s.t. A * volts.(i) > total_voltage: a solution would require
       at least volts.(i) presses of a button activating i, which would
       incur a negative total voltage *)
	    let stop = ref false in
	    for j = 0 to p-1 do
	        let small_but = 
	        	activators.(j) |> List.map (Array.get buts) |> List.filter (fst) 
	        	|> List.map snd
	        	|> List.map List.length 
	        	|> List.fold_left min p in
	        if volts.(j) * small_but > !total_voltage then stop := true
		done;
		if !stop then () else

		(* select button: if any singles then immediately choose them *)
		match !singles with 
		| (i, k) :: q -> begin
			debug () "Found single shortcut on %d x %d (ri0 = %d)\n" i k !ri0;
			let (i, k) = List.hd !singles in
			press_button i k;
	    	deactivate_button i;
	    	singles := q;

	    	if i = i0 then incr ri0;
	    	solve();
	    	if i = i0 then decr ri0;

	    	singles := (i, k) :: q;
	    	unpress_button i k;
	    	activate_button i;
	    end
		| [] -> begin
			(* debug () "No shortcut found for ri0 = %d\n" !ri0; *)
			let i = !ri0 in
			assert (fst buts.(i));
			let b = (snd buts.(i)) in
			(* compute min and max possible presses  *)
			let max_presses = 
				let basic = b
			        |> List.map (fun j -> volts.(j)) 
		    	    |> List.fold_left min (volts.(List.hd b)) 
		    	in
	    	    let advanced = (* for any (i, i') in links, if i' is in b and not i then
			          cannot press b more than volts.(i') - volts.(i) times *)
	    	    	links |> List.filter (fun (i, i') -> List.mem i' b && not (List.mem i b))
	        		|> List.map (fun (i, i') -> volts.(i') - volts.(i))
	          		|> List.fold_left min basic
	          	in
	          	advanced
	    	in
	    	let min_presses = 0 in
	    	(* for k = max_presses downto min_presses do *)
	    	for k = min_presses to max_presses do
	    		press_button i k;
	    		deactivate_button i;

	    		incr ri0;
	    		solve();
	    		decr ri0;

	    		unpress_button i k;
	    		activate_button i;
	    	done
	    end
    	

    end
    (* Start solver *)
	in
	let res =
		try solve (); !best_sol with
		| FOUND -> Some sol
	in
	match res with
	| None -> None
	| Some sol -> begin
		Printf.printf "Solution: ";
		Array.iter (Printf.printf "%d ") sol;
		print_newline ();
		res
	end
	

let go data =
	data |> List.map parse_ligne |> List.map (fun (bs, vs) -> find_optimal_voltage bs vs)
	|> List.map Option.get |> List.map (Array.to_list) |> List.map sum