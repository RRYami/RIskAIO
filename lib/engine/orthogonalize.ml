(** Frozen-hierarchy orthogonalization by modified Gram-Schmidt (agreed plan P3;
    StressTest doc Steps 2-3,5).

    Conventions (documented because every downstream formula depends on them):
    - Columns are demeaned first; the hierarchy [ids] order is the
      orthogonalization order and never changes within a hierarchy version.
    - Residual columns [z_k] satisfy [x_k = sum_{j<k} R0[j][k] z_j + z_k] (unit
      diagonal in the unscaled basis).
    - Output [z] is rescaled per column to the original [x_k] standard deviation
      (sample, ddof=1), so betas stay in original factor units. With that
      scaling [X_demeaned = Z * R] where [R] is upper triangular,
      [R[j][k] = R0[j][k] * sqrt(v_j)] for [j<k] and [R[k][k] = sqrt(v_k)],
      [v_k = Var(z_k)/Var(x_k)] the residual variance ratio.
    - Back-transform: if [y ~ Z beta_z] then original-scale betas are
      [beta_orig = R^-1 beta_z] (upper-triangular solve).
    - Shocks: a row shock [dx] has scaled-Z coordinates [dz = dx * R^-1] and
      conversely [dx = dz * R]. *)

exception Orthogonalize_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Orthogonalize_error s)) fmt

type t = {
  ids : string array;
  means : float array;
  sds_x : float array;
  v : float array;  (** residual variance ratios, v_0 = 1 *)
  r : float array array;  (** scaled basis, upper triangular, p x p *)
  z : float array array;  (** (T, p) scaled orthogonalized, demeaned *)
}

let dot a b =
  let s = ref 0. in
  Array.iteri (fun i x -> s := !s +. (x *. b.(i))) a;
  !s

let col_of mat k = Array.map (fun row -> row.(k)) mat

let orthogonalize ids values =
  let p = Array.length ids in
  let t = Array.length values in
  if p = 0 then err "orthogonalize: no factors";
  if t < 2 then err "orthogonalize: need >= 2 rows, got %d" t;
  Array.iteri
    (fun i row ->
      if Array.length row <> p then
        err "orthogonalize: row %d has %d cols, expected %d" i
          (Array.length row) p)
    values;
  if List.length (List.sort_uniq String.compare (Array.to_list ids)) <> p then
    err "orthogonalize: duplicate factor ids";
  let means =
    Array.init p (fun k ->
        Array.fold_left (fun acc row -> acc +. row.(k)) 0. values
        /. float_of_int t)
  in
  let xc =
    Array.map (fun row -> Array.mapi (fun k x -> x -. means.(k)) row) values
  in
  let sd_of col mean =
    let var =
      Array.fold_left (fun acc x -> acc +. ((x -. mean) ** 2.)) 0. col
      /. float_of_int (t - 1)
    in
    sqrt var
  in
  let sds_x = Array.init p (fun k -> sd_of (col_of xc k) 0.) in
  Array.iteri
    (fun k sd ->
      if sd = 0. || not (Float.is_finite sd) then
        err "orthogonalize: factor %s is constant (zero variance)" ids.(k))
    sds_x;
  let zres = Array.make_matrix t p 0. in
  let r0 = Array.make_matrix p p 0. in
  let v = Array.make p 0. in
  for k = 0 to p - 1 do
    let col = col_of xc k in
    for i = 0 to t - 1 do
      zres.(i).(k) <- col.(i)
    done;
    for j = 0 to k - 1 do
      let zj = col_of zres j in
      let denom = dot zj zj in
      let cur = col_of zres k in
      let coeff = dot zj cur /. denom in
      r0.(j).(k) <- coeff;
      for i = 0 to t - 1 do
        zres.(i).(k) <- zres.(i).(k) -. (coeff *. zj.(i))
      done
    done;
    let zk = col_of zres k in
    let ratio = dot zk zk /. dot col col in
    if (not (Float.is_finite ratio)) || ratio <= 0. then
      err
        "orthogonalize: factor %s is (numerically) in the span of \
         higher-priority factors; residual variance ratio %g"
        ids.(k) ratio;
    v.(k) <- ratio
  done;
  let z =
    Array.init t (fun i -> Array.init p (fun k -> zres.(i).(k) /. sqrt v.(k)))
  in
  let r = Array.make_matrix p p 0. in
  for k = 0 to p - 1 do
    for j = 0 to k do
      r.(j).(k) <- (if j = k then 1. else r0.(j).(k)) *. sqrt v.(j)
    done
  done;
  { ids; means; sds_x; v; r; z }

(** Solve [R x = b] for upper-triangular [r] (p x p) by back-substitution. *)
let solve_upper r b =
  let p = Array.length b in
  let x = Array.make p 0. in
  for k = p - 1 downto 0 do
    let s = ref b.(k) in
    for j = k + 1 to p - 1 do
      s := !s -. (r.(k).(j) *. x.(j))
    done;
    if r.(k).(k) = 0. then err "orthogonalize: singular R at index %d" k;
    x.(k) <- !s /. r.(k).(k)
  done;
  x

(** [dz] (scaled-Z coordinates) for a row shock [dx] in original units:
    [dx = dz * R], so [dz = dx * R^-1] by forward substitution on [R^T]. *)
let shock_to_z orth dx =
  let p = Array.length orth.ids in
  if Array.length dx <> p then err "orthogonalize: shock width mismatch";
  let dz = Array.make p 0. in
  for k = 0 to p - 1 do
    let s = ref dx.(k) in
    for j = 0 to k - 1 do
      s := !s -. (dz.(j) *. orth.r.(j).(k))
    done;
    dz.(k) <- !s /. orth.r.(k).(k)
  done;
  dz

(** Row shock in original units for scaled-Z coordinates [dz]: [dx = dz * R]. *)
let z_to_shock orth dz =
  let p = Array.length orth.ids in
  if Array.length dz <> p then err "orthogonalize: shock width mismatch";
  Array.init p (fun k ->
      let s = ref 0. in
      for j = 0 to k do
        s := !s +. (dz.(j) *. orth.r.(j).(k))
      done;
      !s)

(** Project arbitrary rows (original units, not demeaned) onto this basis:
    returns scaled-Z coordinates per row. Used for out-of-sample rows in CV. *)
let project_rows orth rows =
  Array.map
    (fun row ->
      let dx = Array.mapi (fun k x -> x -. orth.means.(k)) row in
      shock_to_z orth dx)
    rows
