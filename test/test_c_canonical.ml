(* Les trois indices traversent la frontière entre les tables (0..5) et les
   nœuds binaires (à partir de 6). L'oracle est la table de vérité entière. *)
module Var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index = function 0 -> 8 | 1 -> 6 | 2 -> 5 | _ -> invalid_arg "variable"
end

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let variables = [0; 1; 2]
  let value bits i = bits land (1 lsl i) <> 0
  let conjunction = function [] -> t | xs -> conj xs
  let disjunction = function [] -> f | xs -> disj xs

  let dnf mask =
    List.init 8 Fun.id
    |> List.filter (fun bits -> mask land (1 lsl bits) <> 0)
    |> List.map (fun bits -> conjunction (List.map (fun v -> assertvar v (value bits v)) variables))
    |> disjunction

  let cnf mask =
    List.init 8 Fun.id
    |> List.filter (fun bits -> mask land (1 lsl bits) = 0)
    |> List.map (fun bits -> disjunction (List.map (fun v -> assertvar v (not (value bits v))) variables))
    |> conjunction

  let run () =
    let forms = Array.init 256 dnf in
    let alternatives = Array.init 256 cnf in
    for mask = 0 to 255 do
      (* Une comparaison ne parcourt pas les nœuds par des appels au C. *)
      let before = Robdds.C_stats.external_calls () in
      let result = equals forms.(mask) alternatives.(mask) in
      assert (Robdds.C_stats.external_calls () - before = 1);
      assert result;
      assert (equals (not' forms.(mask)) forms.(255 lxor mask));
      for other = 0 to 255 do
        assert (equals forms.(mask) forms.(other) = (mask = other))
      done
    done;
    List.iter (fun var ->
      let positive = asserttrue var and negative = assertfalse var in
      assert (equals positive (not' negative));
      assert (not (equals positive negative));
      (* Les clés OCaml et leur hachage partagent la même canonicité. *)
      let cache = Hashtbl.create 2 in
      Hashtbl.add cache positive ();
      assert (Hashtbl.mem cache (not' negative))
    ) variables;
    assert (equals ((asserttrue 0 &&& f) ||| asserttrue 1) (asserttrue 1));
    Gc.full_major ();
    assert (equals forms.(42) alternatives.(42))
end

module Simple = Make (Robdds.C_simple.Make (Var))
module C64 = Make (Robdds.C64.Make (Var))
module C65 = Make (Robdds.C65.Make (Var))
module C66 = Make (Robdds.C66.Make (Var))
module C67 = Make (Robdds.C67.Make (Var))
module C68 = Make (Robdds.C68.Make (Var))
module C68_noalloc = Make (Robdds.C68_noalloc.Make (Var))

let run name test =
  try test () with exn ->
    Printf.eprintf "Échec de l'égalité canonique : %s\n%!" name;
    raise exn

let () =
  run "C_simple" Simple.run; run "C64" C64.run; run "C65" C65.run;
  run "C66" C66.run; run "C67" C67.run; run "C68" C68.run;
  run "C68_noalloc" C68_noalloc.run
