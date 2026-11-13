module V = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index i = 255 - i
end

module Test (B : Robdds.Intf.S with type var = int) = struct
  open B
  let run () =
    let support = [0; 1; 249; 250; 251; 252; 253; 254; 255] in
    let x = asserttrue 0 and y = asserttrue 1 in
    let p = asserttrue 249 and q = asserttrue 250 and r = asserttrue 255 in
    let shared = (x &&& p) ||| (not' x &&& q) in
    let formulas = [t; f; x; not' x; p; not' p; shared;
                    (shared &&& y) ||| (not' shared &&& r);
                    conj (List.map asserttrue support)] in
    let selections = [[]; [0]; [255]; [249]; [250]; [0; 250; 255]; support;
                      [42]; [0; 0; 250; 250]] in
    List.iter (fun vars ->
      let selected = VarsSet.from_list vars in
      List.iter (fun root ->
        let result = polarity_flip vars root in
        assert (equals result (polarity_flip (List.rev vars) root));
        assert (equals root (polarity_flip vars result));
        assert (equals (not' result) (polarity_flip vars (not' root)));
        for assignment = 0 to (1 lsl List.length support) - 1 do
          let get v =
            let rec find i = function
              | [] -> false
              | x :: xs -> if x = v then assignment land (1 lsl i) <> 0 else find (i+1) xs
            in find 0 support in
          assert (fetch get result = fetch (fun v -> get v <> VarsSet.mem v selected) root)
        done;
        assert (count support result = count support root)
      ) formulas
    ) selections;
    assert (equals (polarity_flip [0; 0] x) (assertfalse 0));
    assert (equals (polarity_flip [0; 1] (equal_var 0 1)) (equal_var 0 1))

  let stress backend =
    let root = (asserttrue 0 &&& assertfalse 250) ||| asserttrue 255 in
    for i = 0 to 99 do
      let vars = if i mod 2 = 0 then [0;250] else [255;1] in
      let flipped = polarity_flip vars root in
      if i mod 7 = 0 then Robdds.C_stats.c68_cache_clear backend;
      if i mod 11 = 0 then Gc.full_major ();
      assert (equals root (polarity_flip vars flipped))
    done
end
module Plain = Test(Robdds.Plain.Make(V))
module Complemented = Test(Robdds.Complemented.Make(V))
module Table = Test(Robdds.Table.Make(V))
module C = Test(Robdds.C_simple.Make(V))
module C64 = Test(Robdds.C64.Make(V))
module C65 = Test(Robdds.C65.Make(V))
module C66 = Test(Robdds.C66.Make(V))
module C67 = Test(Robdds.C67.Make(V))
module C68 = Test(Robdds.C68.Make(V))
module Noalloc = Test(Robdds.C68_noalloc.Make(V))
let () =
  List.iter (fun run -> run ()) [Plain.run; Complemented.run; Table.run; C.run;
    C64.run; C65.run; C66.run; C67.run; C68.run; Noalloc.run];
  let run () = C68.stress Robdds.C_stats.C68; Noalloc.stress Robdds.C_stats.C68_noalloc in
  let worker = Domain.spawn run in
  run (); Domain.join worker;
  Gc.full_major (); Gc.full_major ();
  List.iter (fun backend ->
    Robdds.C_stats.c68_cache_clear backend;
    assert ((Robdds.C_stats.c68_cache_stats backend).live_nodes = 0L)
  ) [Robdds.C_stats.C68; Robdds.C_stats.C68_noalloc]
