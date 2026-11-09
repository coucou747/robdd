external verify_simple : unit -> unit = "caml_test_hash_simple"
external verify64 : unit -> unit = "caml_test_hash64"
external verify65 : unit -> unit = "caml_test_hash65"
external verify66 : unit -> unit = "caml_test_hash66"
external verify67 : unit -> unit = "caml_test_hash67"
external verify68 : unit -> unit = "caml_test_hash68"
let () = verify_simple (); verify64 (); verify65 (); verify66 (); verify67 (); verify68 ()
