(** Ridge-shrunk betas on orthogonalized factors + expanding-window CV (agreed
    plan P3, decisions D4/D6; StressTest doc Steps 3-8).

    Targets are per-instrument/curve/FX/portfolio series [y] aligned with the
    factor panel dates (D4 beta matrix). Fitting is on the scaled orthogonal
    basis [Z] from {!Orthogonalize}: closed-form ridge per orthogonal component,
    [beta_j = (z_j'y) / (z_j'z_j + lambda * s)] with demeaned [y] and scale
    [s = mean_j(z_j'z_j)] so [lambda] is dimensionless and comparable across
    targets/windows (the raw-λ form in the source doc is scale-dependent once Z
    is rescaled to original units). [beta_orig = R^-1 beta_z] is the shrunk,
    order-dependent stress-propagation vector — never reported as OLS. Elastic
    net is deferred (optional P3b). *)

exception Stress_model_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Stress_model_error s)) fmt

type target_kind = Instrument | Curve_tenor | Fx | Credit_curve | Portfolio

let kind_to_string = function
  | Instrument -> "instrument"
  | Curve_tenor -> "curve_tenor"
  | Fx -> "fx"
  | Credit_curve -> "credit_curve"
  | Portfolio -> "portfolio"

type target = {
  kind : target_kind;
  id : string;
  y : float array;  (** aligned with the factor panel dates *)
}

type fit = {
  target_kind : target_kind;
  target_id : string;
  beta_z : float array;  (** on scaled orthogonal basis, hierarchy order *)
  beta_orig : float array;  (** original factor units, hierarchy order *)
  se_orig : float array;  (** approx SEs: sigma^2 propagated through R^-1 *)
  attrib : float array;
      (** approx incremental R^2 given hierarchy (doc Step 6) *)
  mean_y : float;
  sigma : float;  (** residual s.d. *)
  r2 : float;
}

type model = { orth : Orthogonalize.t; lambda : float; fits : fit list }

let demean y =
  let t = Array.length y in
  if t < 2 then err "stress_model: target series too short (%d)" t;
  let mean = Array.fold_left ( +. ) 0. y /. float_of_int t in
  (mean, Array.map (fun v -> v -. mean) y)

(** Ridge fit of one target on a precomputed basis. [orth.z] rows must align
    with [target.y]. *)
let ridge_fit (orth : Orthogonalize.t) target ~lambda =
  if lambda < 0. || not (Float.is_finite lambda) then
    err "stress_model: lambda must be finite and >= 0";
  let z = orth.z in
  let t = Array.length z in
  if Array.length target.y <> t then
    err "stress_model: target %s length %d != factor rows %d" target.id
      (Array.length target.y) t;
  let p = Array.length orth.ids in
  let mean_y, yc = demean target.y in
  let zj_norm2 =
    Array.init p (fun j ->
        let s = ref 0. in
        for i = 0 to t - 1 do
          s := !s +. (z.(i).(j) *. z.(i).(j))
        done;
        !s)
  in
  let scale_s = Array.fold_left ( +. ) 0. zj_norm2 /. float_of_int p in
  let beta_z =
    Array.init p (fun j ->
        let zy = ref 0. in
        for i = 0 to t - 1 do
          zy := !zy +. (z.(i).(j) *. yc.(i))
        done;
        !zy /. (zj_norm2.(j) +. (lambda *. scale_s)))
  in
  let fitted =
    Array.init t (fun i ->
        let s = ref 0. in
        for j = 0 to p - 1 do
          s := !s +. (z.(i).(j) *. beta_z.(j))
        done;
        !s)
  in
  let rss =
    let s = ref 0. in
    for i = 0 to t - 1 do
      s := !s +. ((yc.(i) -. fitted.(i)) ** 2.)
    done;
    !s
  in
  let dof = max 1 (t - 1 - p) in
  let sigma = sqrt (rss /. float_of_int dof) in
  let tss = Array.fold_left (fun a x -> a +. (x ** 2.)) 0. yc in
  let r2 = if tss = 0. then 0. else 1. -. (rss /. tss) in
  let beta_orig = Orthogonalize.solve_upper orth.r beta_z in
  (* SE propagation: Var(beta_orig) ~= R^-1 diag(sigma^2 / z_j'z_j) R^-T,
     shrinkage bias ignored (diagnostic only, doc Step 8). *)
  let rinv_cols =
    Array.init p (fun k ->
        let e = Array.make p 0. in
        e.(k) <- 1.;
        Orthogonalize.solve_upper orth.r e)
  in
  let se_orig =
    Array.init p (fun j ->
        let var = ref 0. in
        for k = 0 to p - 1 do
          var :=
            !var +. ((rinv_cols.(k).(j) ** 2.) *. (sigma ** 2.) /. zj_norm2.(k))
        done;
        sqrt !var)
  in
  let fitted_norm2 = Array.fold_left (fun a x -> a +. (x ** 2.)) 0. fitted in
  let attrib =
    Array.init p (fun j ->
        if fitted_norm2 = 0. then 0.
        else
          let zy = ref 0. in
          for i = 0 to t - 1 do
            zy := !zy +. (z.(i).(j) *. fitted.(i))
          done;
          (!zy ** 2.) /. (zj_norm2.(j) *. fitted_norm2))
  in
  {
    target_kind = target.kind;
    target_id = target.id;
    beta_z;
    beta_orig;
    se_orig;
    attrib;
    mean_y;
    sigma;
    r2;
  }

let fit_target orth target ~lambda = ridge_fit orth target ~lambda

(** Linear (beta) P&L for a shock in original factor units. The repriced P&L
    stays authoritative; this is the attribution cross-check. *)
let predict_pnl fit dx =
  if Array.length dx <> Array.length fit.beta_orig then
    err "stress_model: shock width %d != beta width %d for target %s"
      (Array.length dx)
      (Array.length fit.beta_orig)
      fit.target_id;
  let s = ref 0. in
  Array.iteri (fun j x -> s := !s +. (x *. fit.beta_orig.(j))) dx;
  !s

let slice_rows mat lo hi = Array.sub mat lo (hi - lo)
let slice_vec v lo hi = Array.sub v lo (hi - lo)

(** Expanding-window CV for the relative lambda: orthogonalize and fit on each
    train window only (no leakage), score relative MSE (per-target MSE divided
    by train variance) averaged over targets/folds; smallest lambda wins ties.
    Returns the selected lambda. *)
let select_lambda panel_values ids targets ~grid ~min_train ~n_folds =
  if grid = [] then err "stress_model: empty lambda grid";
  if List.exists (fun l -> l < 0. || not (Float.is_finite l)) grid then
    err "stress_model: lambda grid must be finite and >= 0";
  let t = Array.length panel_values in
  if min_train < Array.length ids + 2 then
    err "stress_model: min_train %d < p+2 %d" min_train (Array.length ids + 2);
  if min_train >= t then err "stress_model: min_train %d >= rows %d" min_train t;
  let step = max 1 ((t - min_train) / max 1 n_folds) in
  let scores =
    List.map
      (fun lambda ->
        let total = ref 0. and count = ref 0 in
        let cutoff = ref min_train in
        while !cutoff < t do
          let hi = min t (!cutoff + step) in
          let train_values = slice_rows panel_values 0 !cutoff in
          let orth_tr = Orthogonalize.orthogonalize ids train_values in
          let test_x = slice_rows panel_values !cutoff hi in
          let test_z = Orthogonalize.project_rows orth_tr test_x in
          List.iter
            (fun target ->
              if Array.length target.y <> t then
                err "stress_model: target %s length mismatch" target.id;
              let y_tr = slice_vec target.y 0 !cutoff in
              let fit = ridge_fit orth_tr { target with y = y_tr } ~lambda in
              let mean_y, _ = demean y_tr in
              let var_y =
                Array.fold_left (fun a x -> a +. ((x -. mean_y) ** 2.)) 0. y_tr
                /. float_of_int (Array.length y_tr - 1)
              in
              let mse = ref 0. in
              for i = 0 to Array.length test_z - 1 do
                let pred = ref fit.mean_y in
                for j = 0 to Array.length ids - 1 do
                  pred := !pred +. (test_z.(i).(j) *. fit.beta_z.(j))
                done;
                let e = target.y.(!cutoff + i) -. !pred in
                mse := !mse +. (e ** 2.)
              done;
              let mse = !mse /. float_of_int (hi - !cutoff) in
              if var_y > 0. then (
                total := !total +. (mse /. var_y);
                incr count))
            targets;
          cutoff := !cutoff + step
        done;
        if !count = 0 then Float.infinity else !total /. float_of_int !count)
      grid
  in
  let best_lambda = ref (List.hd grid) and best = ref Float.infinity in
  List.iter2
    (fun lambda score ->
      if score < !best -. 1e-15 then (
        best := score;
        best_lambda := lambda))
    grid scores;
  !best_lambda

(** Full fit: CV-select lambda (when [grid] non-empty), refit on all rows. *)
let fit_model (fp : Factors.factor_panel) targets ~grid ~min_train ~n_folds =
  let orth = Orthogonalize.orthogonalize fp.ids fp.values in
  let lambda =
    if grid = [] then 0.
    else select_lambda fp.values fp.ids targets ~grid ~min_train ~n_folds
  in
  let fits = List.map (fun target -> ridge_fit orth target ~lambda) targets in
  { orth; lambda; fits }

type factor_diag = {
  factor_id : string;
  v_j : float;
  mostly_explained : bool;  (** v_j < 0.10 (doc Step 8 flag) *)
}

let diagnostics model =
  Array.map
    (fun k ->
      {
        factor_id = model.orth.ids.(k);
        v_j = model.orth.v.(k);
        mostly_explained = model.orth.v.(k) < 0.10;
      })
    (Array.init (Array.length model.orth.ids) (fun k -> k))
  |> Array.to_list
