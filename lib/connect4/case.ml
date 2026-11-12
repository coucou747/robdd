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

(* Les indices sont fixés une fois pour les deux couleurs et les deux états
   de chaque case, en respectant l'ordre Morton de [compare]. *)
let default_copies=2
module Indexed_with_copies (Size : sig val width : int val height : int end) (Copies:sig val copies:int end) = struct
  type nonrec t = t
  let compare = compare
  let equal = equal
  let pp = pp

  let ()=if Copies.copies<>2 && Copies.copies<>3 then invalid_arg "nombre de copies"

  let indices =
    let width = Size.width and height = Size.height in
    if width <= 0 || height <= 0 || width > 65536 || height > 65536 ||
       Int64.mul (Int64.mul (Int64.of_int width) (Int64.of_int height)) (Int64.of_int (2*Copies.copies)) > 0x7fffffffL
    then invalid_arg "Puissance 4 : dimensions invalides pour les indices C";
    let vars = List.init width (fun x ->
      List.init height (fun y ->
        List.concat (List.init Copies.copies (fun board->[make board false x y;make board true x y])))
      |> List.concat) |> List.concat |> List.sort compare in
    let n = List.length vars in
    let indices = Hashtbl.create n in
    List.iteri (fun i v -> Hashtbl.add indices v (n - 1 - i)) vars;
    indices

  let index v = match Hashtbl.find_opt indices v with
    | Some i -> i
    | None -> invalid_arg "Puissance 4 : variable hors du plateau"
end

module Indexed(Size:sig val width:int val height:int end)=Indexed_with_copies(Size)(struct let copies=default_copies end)
