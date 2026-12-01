let out = open_out "/dev/null"
let out = stdout


let start_time = Unix.time ()
let debug () = 
    Printf.fprintf out
let tdebug () = 
	let t = int_of_float (Unix.time () -. start_time) in
    let hours = t  / 3600 in
    let minutes = (t - 3600 * hours) / 60 in
    let seconds = (t - 3600 * hours - 60 * minutes) in
    Printf.fprintf out "[%3d:%02d:%02d] " hours minutes seconds;
    debug ()