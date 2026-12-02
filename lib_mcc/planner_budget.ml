type t = { started : float; seconds : float }
exception Exhausted

let create ~timeout = {started=Unix.gettimeofday();seconds=min 180. (max 0. (timeout *. 0.05))}
let check budget = if Unix.gettimeofday() -. budget.started >= budget.seconds then raise Exhausted
let elapsed budget = max 0. (Unix.gettimeofday() -. budget.started)
let limit budget = budget.seconds
