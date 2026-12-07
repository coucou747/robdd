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

(* Rows with the same positive part share their produced tokens. Replacing
   each family by one representative and the differences from that
   representative preserves the row space exactly, while cancelling the
   repeated outputs in the differences. *)
let family_rows ?(check=fun () -> ()) (inc : Incidence.t) =
  let families = Hashtbl.create (Array.length inc.delta) in
  let order = ref [] in
  Array.iteri (fun index row ->
    check ();
    let positive = List.filter_map (fun (place, amount) ->
      if Z.sign amount > 0 then Some (place, amount) else None) row in
    match Hashtbl.find_opt families positive with
    | Some members -> Hashtbl.replace families positive ((index, row) :: members)
    | None -> Hashtbl.add families positive [index, row]; order := positive :: !order
  ) inc.delta;
  List.rev !order |> List.concat_map (fun key ->
    match List.rev (Hashtbl.find families key) with
    | [] -> []
    | (_, representative) :: rest ->
      representative :: List.map (fun (_, row) ->
        let coefficients = Hashtbl.create (List.length representative + List.length row) in
        (* Build [row - representative].  Starting with the negated
           representative is important for coordinates absent from [row]. *)
        List.iter (fun (p, n) -> Hashtbl.replace coefficients p (Z.neg n)) representative;
        List.iter (fun (p, n) ->
          let previous = Option.value (Hashtbl.find_opt coefficients p) ~default:Z.zero in
          Hashtbl.replace coefficients p (Z.add n previous)) row;
        Hashtbl.fold (fun p n acc -> if Z.equal n Z.zero then acc else (p,n)::acc) coefficients []
      ) rest
  )

module Sparse_row = Map.Make (Int)

exception Sparse_invariant_limit

(* Keep an exact row-echelon basis without expanding sparse incidence rows to
   dense place vectors. For large nets, fill-in is bounded explicitly; on
   exhaustion the caller safely falls back to structural certificates only. *)
let sparse_row_basis ?(check=fun () -> ()) cols rows =
  let pivots = Hashtbl.create (min cols 16_384) in
  let pivot_columns = ref [] and stored_entries = ref 0 in
  let max_entries = 1_000_000 in
  let eliminate row pivot factor =
    Sparse_row.merge (fun _ left right ->
      let value = Q.sub (Option.value ~default:Q.zero left)
          (Q.mul factor (Option.value ~default:Q.zero right)) in
      if Q.sign value = 0 then None else Some value
    ) row pivot in
  List.iter (fun sparse ->
    check ();
    let row = List.fold_left (fun row (column, value) ->
      if Z.equal value Z.zero then row
      else
        let next = Q.add (Option.value ~default:Q.zero (Sparse_row.find_opt column row))
            (Q.of_bigint value) in
        if Q.sign next = 0 then Sparse_row.remove column row
        else Sparse_row.add column next row
    ) Sparse_row.empty sparse in
    let rec reduce row =
      check ();
      match Sparse_row.min_binding_opt row with
      | None -> ()
      | Some (column, factor) ->
        (match Hashtbl.find_opt pivots column with
         | Some pivot -> reduce (eliminate row pivot factor)
         | None ->
           let pivot = Sparse_row.map (fun value -> Q.div value factor) row in
           let entries = Sparse_row.cardinal pivot in
           if !stored_entries + entries > max_entries then raise Sparse_invariant_limit;
           stored_entries := !stored_entries + entries;
           Hashtbl.add pivots column pivot;
           pivot_columns := column :: !pivot_columns)
    in
    reduce row
  ) rows;
  pivots, !pivot_columns

let prepare_basis ~check (inc : Incidence.t) =
  let cols = Array.length inc.incoming in
  let pivots, pivot_columns =
    sparse_row_basis ~check cols (family_rows ~check inc) in
  let pivot_columns = List.sort Int.compare pivot_columns in
  let is_pivot = Array.make cols false in
  List.iter (fun column -> is_pivot.(column) <- true) pivot_columns;
  let free = Array.of_list (List.init cols Fun.id |> List.filter (fun column -> not is_pivot.(column))) in
  (* The public representation is dense vectors, so cap only that output, not
     the sparse elimination. This admits the 10k-place case (about 85 MiB of
     zero-heavy arrays) while preventing quadratic allocation on much larger
     nets. *)
  let max_basis_cells = 32_000_000 in
  if cols > 0 && Array.length free > max_basis_cells / cols then
    raise Sparse_invariant_limit;
  let descending_pivots = List.rev pivot_columns in
  fun ~workers ->
  let workers=if cols>=256 then workers else 1 in
  (* The pivot table is frozen. Each free column has its own vector and
     can be substituted and verified independently. *)
  Mcc_domains.init ~workers (Array.length free) (fun index ->
    check ();
    let backsubstitutions=ref 0 in
    let q = Array.make cols Q.zero in
    q.(free.(index)) <- Q.one;
    List.iter (fun column ->
      incr backsubstitutions;
      if !backsubstitutions land 255 = 0 then check ();
      let pivot = Hashtbl.find pivots column in
      let value = Sparse_row.fold (fun other coefficient total ->
        if other = column then total
        else Q.add total (Q.mul coefficient q.(other))
      ) pivot Q.zero in
      if Q.sign value <> 0 then q.(column) <- Q.neg value
    ) descending_pivots;
    let vector = primitive q in
    if not (verify inc vector) then failwith "internal error: invalid P-invariant basis vector";
    vector
  )

let basis ?(check=fun () -> ()) ?(workers=1) inc =
  let build=prepare_basis ~check inc in
  build ~workers

let nonnegative_vectors ?(max_candidates=4096) vectors =
  let n = Array.length vectors in
  if n = 0 then [||] else
  let seen = Hashtbl.create 32 and result = ref [] and attempts = ref 0 in
  let remember v =
    let key = Array.to_list v |> List.map Z.to_string |> String.concat "," in
    if not (Hashtbl.mem seen key) then (Hashtbl.add seen key (); result := v :: !result)
  in
  let add q =
    if !attempts < max_candidates then begin
      incr attempts;
      let v = primitive (Array.map Q.of_bigint q) in
      if Array.exists (fun x -> Z.sign x < 0) v then ()
      else if Array.for_all (fun x -> Z.equal x Z.zero) v then ()
      else remember v
    end
  in
  (* Test basis vectors directly. Converting every dense vector through Q
     creates substantial temporary garbage on large sparse models. *)
  Array.iter (fun vector ->
    if !attempts < max_candidates then begin
      incr attempts;
      let minimum = Array.fold_left Z.min Z.zero vector
      and maximum = Array.fold_left Z.max Z.zero vector in
      if Z.sign minimum >= 0 && Z.sign maximum > 0 then remember vector
      else if Z.sign maximum <= 0 && Z.sign minimum < 0 then
        remember (Array.map Z.neg vector)
    end
  ) vectors;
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

let find_nonnegative ~check inc basis =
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
  if not !complete then begin
    (* Pairwise cone search costs O(rank^2 * places). For large sparse nets,
       still retain any nonnegative basis vectors, but avoid allocating
       thousands of full-width candidate vectors. *)
    let cells = Array.length basis * Array.length inc.incoming in
    let max_candidates = if cells > 4_000_000 then Array.length basis else 4096 in
    Array.iter (fun v -> check (); if verify inc v then accept v)
      (nonnegative_vectors ~max_candidates basis)
  end;
  { basis; nonnegative=Array.of_list (List.rev !vectors); nonnegative_complete= !complete }

let prepare_find ~check inc =
  let empty={basis=[||];nonnegative=[||];nonnegative_complete=false} in
  try
    let build=prepare_basis ~check inc in
    fun ~workers -> find_nonnegative ~check inc (build ~workers)
  with Sparse_invariant_limit -> fun ~workers:_ -> empty

let find ?(check=fun () -> ()) ?(workers=1) inc =
  let finish=prepare_find ~check inc in
  finish ~workers
