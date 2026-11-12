external standard : unit -> unit = "caml_test_c68_cache"
external noalloc : unit -> unit = "caml_test_c68_noalloc_cache"
let () = standard (); noalloc ()
