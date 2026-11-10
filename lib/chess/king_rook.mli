type turn = White | Black
type position = { white_king : int; black_king : int; rook : int option; turn : turn }
type move = { piece : string; from_square : int; to_square : int; capture : bool; position : position }
type outcome = Mate_in of int | Draw
type table
val square : string -> int
val square_name : int -> string
val valid : position -> bool
val checked : position -> bool
val moves : position -> move list
val build : unit -> table
val outcome : table -> position -> outcome
val best_moves : table -> position -> move list
(* La seconde valeur indique une répétition dans la ligne principale. *)
val principal_variation : table -> position -> move list * bool
