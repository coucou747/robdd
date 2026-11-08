let rec ( ** ) a b =
  if b = 0 then 1
  else if b mod 2 = 0 then
    let o = a ** (b / 2) in o * o
  else a * (a ** (b - 1))

let hashtbl_size = 512
let lim_generation = 32 * 1024 * 1024

let next =
  let r = ref 0 in
  fun () -> incr r; !r
