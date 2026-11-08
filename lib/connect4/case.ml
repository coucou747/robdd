(* https://fgiesen.wordpress.com/2009/12/13/decoding-morton-codes/ *)
let part1_by_1 x =
  let x = x land 0x0000ffff in
  let x = (x lxor (x lsl 8)) land 0x00ff00ff in
  let x = (x lxor (x lsl 4)) land 0x0f0f0f0f in
  let x = (x lxor (x lsl 2)) land 0x33333333 in
  let x = (x lxor (x lsl 1)) land 0x55555555 in
  x

let morton x y = part1_by_1 x lor (part1_by_1 y lsl 1)

type t = int * int * int * bool * int
let make board color x y = (morton x y, x, y, color, board)
let pp f (_, x, y, color, board) = Format.fprintf f "(%d, %b, %i, %i)" board color x y
let compare (m1, _, _, color1, board1) (m2, _, _, color2, board2) =
    let c = compare m1 m2 in
    if c = 0 then compare (color1, board1) (color2, board2)
    else c

let equal a b = a = b
