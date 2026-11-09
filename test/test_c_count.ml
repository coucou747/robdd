module Var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 127 then invalid_arg "variable" else 127 - i
end

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let vars = [0; 2; 60; 122; 125; 127]

  let run () =
    let x = asserttrue 0 and y = asserttrue 122 and z = asserttrue 127 in
    let formulas = [
      t; f; x; not' x; y; not' y; z; not' z;
      x &&& y; x ||| z; (x &&& y) ||| (not' x &&& z);
      (x ||| y) &&& (not' y ||| z)
    ] in
    List.iter (fun bdd ->
      let expected = ref 0 in
      for bits = 0 to (1 lsl List.length vars) - 1 do
        let occupied v =
          let rec find i = function
            | [] -> false
            | x :: xs -> if x = v then bits land (1 lsl i) <> 0 else find (i + 1) xs
          in find 0 vars
        in
        if fetch occupied bdd then incr expected
      done;
      assert (count (List.rev vars) bdd = !expected);
      Gc.full_major ();
      assert (count vars bdd = !expected)
    ) formulas;
    assert (count [] t = 1 && count [] f = 0);
    assert (count [0; 2; 60] (asserttrue 2) = 4);
    assert (try ignore (count [0] (x ||| z)); false with Invalid_argument _ -> true);
    assert (try ignore (count [0; 0] x); false with Invalid_argument _ -> true);
    (* L'interface renvoie des int OCaml : les grands comptes conservent
       l'arithmétique modulaire des autres implémentations. *)
    let many n = List.init n Fun.id in
    assert (count (many (Sys.int_size - 1)) t = min_int);
    assert (count (many Sys.int_size) t = 0);
    assert (count (many Sys.int_size) f = 0);
    assert (count (many Sys.int_size) x = min_int)
end

module Simple = Make (Robdds.C_simple.Make (Var))
module C64 = Make (Robdds.C64.Make (Var))
module C65 = Make (Robdds.C65.Make (Var))
module C66 = Make (Robdds.C66.Make (Var))
module C67 = Make (Robdds.C67.Make (Var))
module C68 = Make (Robdds.C68.Make (Var))

let () =
  Simple.run (); C64.run (); C65.run (); C66.run (); C67.run (); C68.run ()
