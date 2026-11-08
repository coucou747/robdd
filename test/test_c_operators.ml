module Int_var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = if i < 0 || i > 15 then invalid_arg "indice hors limites" else 15 - i
end

type expr = Var of int | Not of expr | And of expr * expr | Or of expr * expr

let rec evaluate bits = function
  | Var i -> bits land (1 lsl i) <> 0
  | Not a -> not (evaluate bits a)
  | And (a, b) -> evaluate bits a && evaluate bits b
  | Or (a, b) -> evaluate bits a || evaluate bits b

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  let rec build = function
    | Var i -> asserttrue i
    | Not a -> not' (build a)
    | And (a, b) -> build a &&& build b
    | Or (a, b) -> build a ||| build b

  let run () =
    (* Deux poignées égales doivent également avoir le même hachage OCaml. *)
    let check_key a b =
      let cache = Hashtbl.create 2 in
      Hashtbl.add cache a true;
      assert (Hashtbl.find_opt cache b = Some true)
    in
    let x = asserttrue 0 and y = asserttrue 0 in
    check_key x y;
    check_key (not' x) (not' y);
    (* Les supports sont différents et les indices ne sont pas consécutifs.
       Les opérations ne doivent pas reconstruire les opérandes via [node]. *)
    let a = asserttrue 0 &&& assertfalse 4 in
    let b = asserttrue 2 ||| asserttrue 7 in
    let before = Robdds.C_stats.node_calls () in
    let both = a &&& b and either = a ||| b in
    ignore (not' a); ignore (equals a b);
    assert (Robdds.C_stats.node_calls () = before);
    for bits = 0 to 255 do
      let get i = bits land (1 lsl i) <> 0 in
      assert (fetch get both = (get 0 && not (get 4) && (get 2 || get 7)));
      assert (fetch get either = ((get 0 && not (get 4)) || get 2 || get 7))
    done;
    let rng = Random.State.make [| 0x5eed; 0x68 |] in
    let rec expr depth =
      if depth = 0 then Var (Random.State.int rng 10) else
      match Random.State.int rng 4 with
      | 0 -> Not (expr (depth - 1))
      | 1 -> And (expr (depth - 1), expr (depth - 1))
      | _ -> Or (expr (depth - 1), expr (depth - 1))
    in
    for iteration = 1 to 30 do
      (* Une même fonction et son complément réapparaissent dans les branches. *)
      let shared = expr 5 and left = expr 5 and right = expr 5 in
      let formula = Or (And (shared, left), And (Not shared, right)) in
      let bdd = build formula in
      if iteration mod 5 = 0 then Gc.full_major ();
      for _ = 1 to 120 do
        let bits = Random.State.int rng (1 lsl 10) in
        let actual = fetch (fun i -> bits land (1 lsl i) <> 0) bdd in
        assert (actual = evaluate bits formula)
      done
    done
end

module Simple = Make (Robdds.C_simple.Make (Int_var))
module C64 = Make (Robdds.C64.Make (Int_var))
module C65 = Make (Robdds.C65.Make (Int_var))
module C66 = Make (Robdds.C66.Make (Int_var))
module C67 = Make (Robdds.C67.Make (Int_var))
module C68 = Make (Robdds.C68.Make (Int_var))
let run name test =
  try test () with exn ->
    Printf.eprintf "Échec de l'implémentation %s\n%!" name;
    raise exn

let () = run "Simple" Simple.run; run "C64" C64.run; run "C65" C65.run; run "C66" C66.run; run "C67" C67.run; run "C68" C68.run
