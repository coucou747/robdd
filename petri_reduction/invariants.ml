type vector = Z.t array
type t = { basis : vector array; nonnegative : vector array; nonnegative_complete : bool }

let gcd_array a = Array.fold_left Z.gcd Z.zero a |> Z.abs
let lcm a b = if Z.equal a Z.zero || Z.equal b Z.zero then Z.zero else Z.div (Z.mul a b) (Z.gcd a b) |> Z.abs

let primitive qvector =
  let denominator = Array.fold_left (fun d q -> lcm d (Q.den q)) Z.one qvector in
  let values = Array.map (fun q -> Z.mul (Q.num q) (Z.div denominator (Q.den q))) qvector in
  let divisor = gcd_array values in
  let values = if Z.equal divisor Z.zero then values else Array.map (fun n -> Z.div n divisor) values in
  let first = Array.find_opt (fun n -> not (Z.equal n Z.zero)) values in
  match first with Some n when Z.sign n < 0 -> Array.map Z.neg values | _ -> values

let verify (inc : Incidence.t) v =
  Array.length v = Array.length inc.incoming
  && Array.for_all (fun row ->
    let total = ref Z.zero in
    List.iter (fun (i,d) -> if Z.sign v.(i) <> 0 then
      total := Z.add !total (Z.mul v.(i) d)) row;
    Z.equal !total Z.zero
  ) inc.delta

let basis ?(check=fun () -> ()) (inc : Incidence.t) =
  let rows = Array.length inc.delta in
  let cols = Array.length inc.incoming in
  let a=Array.map(fun sparse->
    let row=Array.make cols Q.zero in
    List.iter(fun (i,d)->row.(i)<-Q.of_bigint d)sparse;row)inc.delta in
  let pivot_cols = ref [] and rank = ref 0 in
  for col = 0 to cols - 1 do
    check ();
    let pivot = ref None in
    for row = !rank to rows - 1 do
      if !pivot = None && not (Q.equal a.(row).(col) Q.zero) then pivot := Some row
    done;
    match !pivot with
    | None -> ()
    | Some p ->
      let swap = a.(!rank) in a.(!rank) <- a.(p); a.(p) <- swap;
      let divisor = a.(!rank).(col) in
      for j = col to cols - 1 do a.(!rank).(j) <- Q.div a.(!rank).(j) divisor done;
      for row = 0 to rows - 1 do
        if row <> !rank then begin
          let factor = a.(row).(col) in
          if not (Q.equal factor Q.zero) then
            for j = col to cols - 1 do a.(row).(j) <- Q.sub a.(row).(j) (Q.mul factor a.(!rank).(j)) done
        end
      done;
      pivot_cols := col :: !pivot_cols;
      incr rank
  done;
  let pivots = List.rev !pivot_cols in
  let free = List.init cols Fun.id |> List.filter (fun c -> not (List.mem c pivots)) in
  Array.of_list (List.map (fun f ->
    let q = Array.make cols Q.zero in
    q.(f) <- Q.one;
    List.iteri (fun row c -> q.(c) <- Q.neg a.(row).(f)) pivots;
    let vector = primitive q in
    if not (verify inc vector) then failwith "internal error: invalid P-invariant basis vector";
    vector
  ) free)

let nonnegative_vectors ?(max_candidates=4096) vectors =
  let n = Array.length vectors in
  if n = 0 then [||] else
  let seen = Hashtbl.create 32 and result = ref [] and attempts = ref 0 in
  let add q =
    if !attempts < max_candidates then begin
      incr attempts;
      let v = primitive (Array.map Q.of_bigint q) in
      if Array.exists (fun x -> Z.sign x < 0) v then ()
      else if Array.for_all (fun x -> Z.equal x Z.zero) v then ()
      else
        let key = Array.to_list v |> List.map Z.to_string |> String.concat "," in
        if not (Hashtbl.mem seen key) then (Hashtbl.add seen key (); result := v :: !result)
    end
  in
  Array.iter add vectors;
  (* The positive cone may not contain a nullspace basis vector. Bounded
     pairwise combinations find useful certificates without trusting them. *)
  for i = 0 to n - 1 do
    if !attempts < max_candidates then
      for j = i + 1 to n - 1 do
        if !attempts < max_candidates then
          for a = -4 to 4 do
            if !attempts < max_candidates then
              for b = -4 to 4 do
                if a <> 0 && b <> 0 && !attempts < max_candidates then
                  let q = Array.mapi (fun k x -> Z.add (Z.mul (Z.of_int a) x) (Z.mul (Z.of_int b) vectors.(j).(k))) vectors.(i) in
                  add q
              done
          done
      done
  done;
  Array.of_list (List.rev !result)

(* A row with nonzero entries in two places puts both in the same block.
   The nonnegative cone is a product across blocks, so each ray belongs
   to exactly one block. *)
let components (inc : Incidence.t) =
  let n = Array.length inc.incoming in
  let parent = Array.init n Fun.id in
  let rec root i =
    if parent.(i) = i then i else begin
      let r = root parent.(i) in
      parent.(i) <- r;
      r
    end in
  let supports = Array.map (fun row ->
    match List.rev_map fst row with
    | [] -> []
    | i :: rest as support -> List.iter (fun j -> parent.(root j) <- root i) rest; support
  ) inc.delta in
  let places = Array.make n [] and rows = Array.make n [] in
  for i = n - 1 downto 0 do
    let r = root i in
    places.(r) <- i :: places.(r)
  done;
  Array.iteri (fun row -> function
    | [] -> ()
    | i :: _ -> let r = root i in rows.(r) <- row :: rows.(r)
  ) supports;
  Array.to_list (Array.mapi (fun i ps -> Array.of_list ps, rows.(i)) places)
  |> List.filter (fun (ps, _) -> Array.length ps > 0)
  |> List.sort (fun (a, _) (b, _) -> Int.compare a.(0) b.(0))

let enumerate ~check (inc : Incidence.t) places rows accept =
  let open Apron in
  let dimension = Array.length places in
  (* Bound the size of the intermediate double-description matrices.
     Components already processed remain available if Polka hits the limit. *)
  let max_entries = 250_000 in
  if dimension > max_entries / (dimension + List.length rows + 1) then false
  else begin
    let coefficient z = Coeff.Scalar (Scalar.Mpqf (Mpqf.of_string (Z.to_string z))) in
    let one = coefficient Z.one in
    let constraint_ typ terms constant =
      Lincons0.make (Linexpr0.of_list None terms constant) typ in
    let equations = List.map (fun r ->
      let terms = ref [] in
      Array.iteri (fun i p ->
        let d = Net.weight p inc.delta.(r) in
        if Z.sign d <> 0 then terms := (coefficient d, i) :: !terms) places;
      constraint_ Lincons0.EQ !terms None
    ) rows in
    let normalized = constraint_ Lincons0.EQ (List.init dimension (fun i -> one, i))
      (Some (coefficient Z.minus_one)) in
    let nonnegative = List.init dimension (fun i -> constraint_ Lincons0.SUPEQ [one, i] None) in
    let manager = Polka.manager_alloc_loose () in
    let set_limit id =
      let options = Manager.get_funopt manager id in
      Manager.set_funopt manager id {options with max_object_size=max_entries} in
    List.iter set_limit [Manager.Funid_meet_lincons_array; Manager.Funid_to_generator_array];
    check ();
    try
      let poly = Abstract0.of_lincons_array manager 0 dimension
        (Array.of_list (normalized :: equations @ nonnegative)) in
      let constructed_exactly = Manager.get_flag_exact manager in
      let generators = Abstract0.to_generator_array manager poly in
      let complete = ref (constructed_exactly && Manager.get_flag_exact manager) in
      Array.iter (fun g ->
        check ();
        let coordinates = Array.init dimension (fun i ->
          match Linexpr0.get_coeff g.Generator0.linexpr0 i with
          | Coeff.Scalar (Scalar.Mpqf q) -> Some (Q.of_string (Mpqf.to_string q))
          | Coeff.Scalar s when Scalar.equal_int s 0 -> Some Q.zero
          | _ -> None) in
        if g.typ <> Generator0.VERTEX || Array.exists Option.is_none coordinates then
          complete := false
        else begin
          let q = Array.map Option.get coordinates in
          if Array.exists (fun x -> Q.sign x < 0) q
             || not (Q.equal (Array.fold_left Q.add Q.zero q) Q.one) then complete := false
          else begin
            let vector = Array.make (Array.length inc.incoming) Z.zero in
            Array.iteri (fun i v -> vector.(places.(i)) <- v) (primitive q);
            if verify inc vector then accept vector else complete := false
          end
        end
      ) generators;
      !complete
    with Manager.Error _ -> false
  end

let find_dense ?(check=fun () -> ()) inc =
  let basis = basis ~check inc in
  let seen = Hashtbl.create 32 and vectors = ref [] in
  let accept v =
    if not (Hashtbl.mem seen v) then begin
      Hashtbl.add seen v ();
      vectors := v :: !vectors
    end in
  let complete = ref true in
  List.iter (fun (places, rows) ->
    if not (enumerate ~check inc places rows accept) then complete := false
  ) (components inc);
  if not !complete then Array.iter (fun v ->
    check ();
    if verify inc v then accept v
  ) (nonnegative_vectors basis);
  { basis; nonnegative=Array.of_list (List.rev !vectors); nonnegative_complete= !complete }

(* Rational elimination and its dense output can both grow quadratically.
   Leave discovery incomplete when its working set is too wide. The solver
   still checks guards, updates and bounds for every reachable marking. *)
let find ?(check=fun () -> ()) (inc:Incidence.t) =
  let places=Array.length inc.incoming and transitions=Array.length inc.delta in
  let max_cells=4_000_000 in
  if places>0 && (places>max_cells/places || transitions>max_cells/places) then
    {basis=[||];nonnegative=[||];nonnegative_complete=false}
  else find_dense ~check inc
