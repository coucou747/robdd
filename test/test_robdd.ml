module Int_var = struct
  type t = int
  (* compare n'est pas tenu de renvoyer -1 ou 1. *)
  let compare a b = 3 * Int.compare a b
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 15 then invalid_arg "indice hors limites" else 15 - i
end

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let vars = [0; 1; 2]
  let assignment bits v = bits land (1 lsl v) <> 0
  let check b expected =
    for bits = 0 to 7 do
      assert (fetch (assignment bits) b = expected bits)
    done

  let formula mask =
    List.init 8 (fun bits ->
      if mask land (1 lsl bits) = 0 then f
      else conj (List.map (fun v -> assertvar v (assignment bits v)) vars))
    |> disj

  let run () =
    check t (fun _ -> true);
    check f (fun _ -> false);
    let formulas = Array.init 256 formula in
    Array.iteri (fun mask b ->
      check b (fun bits -> mask land (1 lsl bits) <> 0);
      check (not' b) (fun bits -> mask land (1 lsl bits) = 0);
      let expected = List.length (List.filter (fun bits -> mask land (1 lsl bits) <> 0)
        [0; 1; 2; 3; 4; 5; 6; 7]) in
      assert (count vars b = expected);
      assert (count vars (not' b) = 8 - expected);
      let visited = ref 0 in
      iter (fun _ -> incr visited) vars b;
      assert (!visited = expected)
    ) formulas;
    for a = 0 to 255 do
      for b = 0 to 255 do
        let x = formulas.(a) and y = formulas.(b) in
        check (x &&& y) (fun bits -> (a land b) land (1 lsl bits) <> 0);
        check (x ||| y) (fun bits -> (a lor b) land (1 lsl bits) <> 0)
      done
    done;
    check (equal_var 0 2) (fun bits -> assignment bits 0 = assignment bits 2);
    check (remove_variables (VarsSet.singleton 0) (asserttrue 0 &&& asserttrue 2))
      (fun bits -> assignment bits 2);
    check (rename_variables (VarsMap.singleton 0 1) (asserttrue 0 &&& asserttrue 2))
      (fun bits -> assignment bits 1 && assignment bits 2);
    let a = conj (List.init 4 asserttrue) in
    let b = conj (List.init 4 (fun i -> assertfalse (i + 4))) in
    let big = a &&& b in
    for bits = 0 to 255 do
      let get = assignment bits in
      let expected = bits land 15 = 15 && bits land 240 = 0 in
      assert (fetch get big = expected);
      assert (fetch get (big ||| asserttrue 7) = (expected || get 7));
      assert (not (fetch get (big &&& not' b)))
    done;
    assert (equals (big &&& t) big);
    assert (equals (a &&& not' a) f);
    assert (count (List.init 8 Fun.id) big = 1);
    assert (equals (remove_variables (VarsSet.from_list [4; 5; 6; 7]) big) a);
    (* Huit variables forcent les versions hybrides à créer des nœuds. *)
    let anchor = conj (List.init 6 (fun i -> asserttrue (i + 2))) in
    let x = asserttrue 0 and y = asserttrue 1 in
    let simplified = anchor &&& (x ||| y) &&& (x ||| not' y) in
    assert (equals simplified (anchor &&& x));
    assert (count [0; 2; 3; 4; 5; 6; 7] simplified = 1);
    let quantified = remove_variables (VarsSet.singleton 1) (anchor &&& x &&& y) in
    assert (count [0; 2; 3; 4; 5; 6; 7] quantified = 1)

end

module Plain = Make (Robdds.Plain.Make (Int_var))
module Complemented = Make (Robdds.Complemented.Make (Int_var))
module Table = Make (Robdds.Table.Make (Int_var))

module C_simple = Make (Robdds.C_simple.Make (Int_var))
module C64 = Make (Robdds.C64.Make (Int_var))
module C65 = Make (Robdds.C65.Make (Int_var))
module C66 = Make (Robdds.C66.Make (Int_var))
module C67 = Make (Robdds.C67.Make (Int_var))
module C68 = Make (Robdds.C68.Make (Int_var))

let run name test =
  try test () with exn ->
    Printf.eprintf "Échec de l'implémentation %s\n%!" name;
    raise exn

let () =
  run "Plain" Plain.run; run "Complemented" Complemented.run; run "Table" Table.run;
  run "C_simple" C_simple.run; run "C64" C64.run; run "C65" C65.run; run "C66" C66.run; run "C67" C67.run; run "C68" C68.run
