module Int_var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 15 then invalid_arg "indice hors limites" else 15 - i
end

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let exercise () =
    let held = conj (List.init 10 (fun i -> assertvar i (i mod 2 = 0))) in
    for _ = 1 to 50 do
      let temporary = not' held &&& asserttrue 11 in
      Gc.minor ();
      assert (fetch (fun i -> i mod 2 = 0) held);
      assert (not (fetch (fun i -> i mod 2 = 0) temporary))
    done;
    Gc.full_major ();
    assert (count (List.init 10 Fun.id) held = 1)
  let run () =
    Gc.full_major (); Gc.full_major ();
    let before = Robdds.C_stats.live_handles () in
    exercise ();
    Gc.full_major (); Gc.full_major ();
    let after = Robdds.C_stats.live_handles () in
    if after > before then
      failwith (Printf.sprintf "poignées C non libérées : %d avant, %d après" before after)
end

module A = Make (Robdds.C_simple.Make (Int_var))
module B = Make (Robdds.C64.Make (Int_var))
module C = Make (Robdds.C65.Make (Int_var))
module D = Make (Robdds.C66.Make (Int_var))
module E = Make (Robdds.C67.Make (Int_var))
module F = Make (Robdds.C68.Make (Int_var))
module G = Make (Robdds.C68_noalloc.Make (Int_var))

module Wide_index = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = i
end

module Check_c68_index_bounds (B : Robdds.Intf.S with type var = int) = struct
  open B
  let run () =
    let top_index = asserttrue 255 in
    assert (count [255] top_index = 1);
    let renamed = rename_variables (VarsMap.singleton 254 255) (asserttrue 254) in
    assert (count [255] renamed = 1);
    assert (try ignore (asserttrue 256); false with Invalid_argument _ -> true);
    assert (try
      ignore (rename_variables (VarsMap.singleton 254 256) (asserttrue 254));
      false
    with Invalid_argument _ -> true)
end

module H = Check_c68_index_bounds (Robdds.C68.Make (Wide_index))
module I = Check_c68_index_bounds (Robdds.C68_noalloc.Make (Wide_index))

let () =
  A.run (); B.run (); C.run (); D.run (); E.run (); F.run (); G.run ();
  H.run (); I.run ();
  (* Les caches et compteurs C sont globaux : les domaines partagent les mêmes
     backends et exécutent aussi des collections pendant les opérations. *)
  if not (Array.mem "--no-domains" Sys.argv) then begin
    let worker = Domain.spawn (fun () -> B.exercise (); F.exercise (); G.exercise ()) in
    C.exercise (); E.exercise ();
    Domain.join worker;
    Gc.full_major (); Gc.full_major ()
  end
