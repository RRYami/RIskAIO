(** Stress-model validation + governance diagnostics (agreed plan P7).

    Three checks, all pure functions on an aligned factor panel + targets:
    - [factor_benchmarks]: built factor vs an independent benchmark series
      (first constituent for [Weighted], tenor-mean diff for [Curve_pc]) —
      correlation and RMS deviation. Catches construction/spec errors.
    - [window_backtest]: walk-forward multi-day window test: fit on data before
      each origin (fixed [lambda], caller typically passes the full-sample CV
      choice), predict each target's cumulative change over the next
      [window_days] via [beta_orig . dx], compare with the actual cumulative
      change. Errors are per-target MAE/RMSE/bias.
    - [beta_churn]: |beta_b - beta_a| per target/factor between two fits, scaled
      by the later fit's SE (doc Step 8 instability diagnostic). *)

exception Validation_error of string

let err fmt = Printf.ksprintf (fun s -> raise (Validation_error s)) fmt

open Risk_core

let pearson a b =
  let n = Array.length a in
  if n <> Array.length b then err "validation: pearson length mismatch";
  if n < 2 then err "validation: pearson needs at least 2 observations";
  let mean v = Array.fold_left ( +. ) 0. v /. float_of_int n in
  let ma, mb = (mean a, mean b) in
  let cov = ref 0. and va = ref 0. and vb = ref 0. in
  for i = 0 to n - 1 do
    let da = a.(i) -. ma and db = b.(i) -. mb in
    cov := !cov +. (da *. db);
    va := !va +. (da ** 2.);
    vb := !vb +. (db ** 2.)
  done;
  if !va = 0. || !vb = 0. then err "validation: pearson zero-variance series"
  else !cov /. sqrt (!va *. !vb)

type benchmark_row = {
  factor_id : string;
  benchmark_id : string;
  correlation : float;
  rms_deviation : float;
}

let changes_on_dates panel sid ret_type =
  let aligned_dates, levels =
    Stress_panel.aligned panel [ sid ] ~policy:Stress_panel.Intersection
  in
  let col = Array.map (fun r -> r.(0)) levels in
  let changes =
    match ret_type with
    | Factors.Diff ->
        Array.init (Array.length col - 1) (fun i -> col.(i + 1) -. col.(i))
    | _ ->
        Array.init
          (Array.length col - 1)
          (fun i ->
            let prev = col.(i) and cur = col.(i + 1) in
            match ret_type with
            | Factors.Simple ->
                if prev <= 0. then
                  err "validation: non-positive level in simple return for %s"
                    sid
                else (cur /. prev) -. 1.
            | Factors.Log_return ->
                if prev <= 0. || cur <= 0. then
                  err "validation: non-positive level in log return for %s" sid
                else Float.log (cur /. prev)
            | Factors.Diff -> assert false)
  in
  let tbl = Hashtbl.create 1024 in
  Array.iteri
    (fun i d -> Hashtbl.replace tbl (Calendar.to_ordinal d) changes.(i))
    (Array.sub aligned_dates 1 (Array.length changes));
  tbl

let factor_benchmarks (panel : Stress_panel.panel) specs
    (fp : Factors.factor_panel) =
  let spec_by_id =
    List.map (fun (s : Factors.factor_spec) -> (s.id, s)) specs
    |> List.to_seq |> Hashtbl.of_seq
  in
  Array.to_list fp.ids
  |> List.filter_map (fun fid ->
      match Hashtbl.find_opt spec_by_id fid with
      | None -> err "validation: no spec for factor %s" fid
      | Some (spec : Factors.factor_spec) -> (
          let j = Factors.factor_index fp fid in
          let built = Array.map (fun r -> r.(j)) fp.values in
          let lookup_change tbl d =
            match Hashtbl.find_opt tbl (Calendar.to_ordinal d) with
            | Some v -> v
            | None ->
                err "validation: factor %s missing benchmark change on %s" fid
                  (Calendar.to_string d)
          in
          let bench =
            match spec.construct with
            | Factors.Weighted { constituents = c0 :: _; _ } ->
                let tbl = changes_on_dates panel c0 spec.ret_type in
                let b = Array.map (fun d -> lookup_change tbl d) fp.dates in
                Some (c0, b)
            | Factors.Curve_pc { series_ids; _ } ->
                let tbls =
                  List.map
                    (fun sid -> changes_on_dates panel sid Factors.Diff)
                    series_ids
                in
                let b =
                  Array.map
                    (fun d ->
                      let s = ref 0. in
                      List.iter
                        (fun tbl -> s := !s +. lookup_change tbl d)
                        tbls;
                      !s /. float_of_int (List.length tbls))
                    fp.dates
                in
                Some ("tenor_mean_diff", b)
            | _ -> None
          in
          match bench with
          | None -> None
          | Some (bench_id, b) ->
              let rms =
                sqrt
                  (Array.fold_left
                     (fun acc i -> acc +. ((built.(i) -. b.(i)) ** 2.))
                     0.
                     (Array.init (Array.length built) (fun i -> i))
                  /. float_of_int (Array.length built))
              in
              Some
                {
                  factor_id = fid;
                  benchmark_id = bench_id;
                  correlation = pearson built b;
                  rms_deviation = rms;
                }))

type target_error = {
  kind : Stress_model.target_kind;
  target_id : string;
  n_windows : int;
  mae : float;
  rmse : float;
  bias : float;
}

type backtest_result = {
  n_windows : int;
  window_days : int;
  errors : target_error list;
}

let window_backtest (fp : Factors.factor_panel) targets ~lambda ~window_days
    ~step_days ~min_train =
  let t = Array.length fp.values in
  let p = Array.length fp.ids in
  if window_days < 1 || step_days < 1 then
    err "validation: window/step must be >= 1";
  if min_train < p + 2 then
    err "validation: min_train %d < p+2 %d" min_train (p + 2);
  if min_train + window_days > t then
    err "validation: no full window fits after min_train %d (rows %d)" min_train
      t;
  List.iter
    (fun (tg : Stress_model.target) ->
      if Array.length tg.y <> t then
        err "validation: target %s length mismatch" tg.id)
    targets;
  let stats = Hashtbl.create 64 in
  List.iter
    (fun (tg : Stress_model.target) ->
      Hashtbl.replace stats (tg.kind, tg.id) (0, 0., 0., 0.))
    targets;
  let add_err (tg : Stress_model.target) e =
    let n, sae, sse, sbias = Hashtbl.find stats (tg.kind, tg.id) in
    Hashtbl.replace stats (tg.kind, tg.id)
      (n + 1, sae +. abs_float e, sse +. (e ** 2.), sbias +. e)
  in
  let n_windows = ref 0 in
  let origin = ref min_train in
  while !origin + window_days <= t do
    let hi = !origin + window_days in
    let train_values = Array.sub fp.values 0 !origin in
    let orth = Orthogonalize.orthogonalize fp.ids train_values in
    (* dx over the window, in the origin-fit basis' factor order (= fp.ids) *)
    let dx = Array.make p 0. in
    for i = !origin to hi - 1 do
      for j = 0 to p - 1 do
        dx.(j) <- dx.(j) +. fp.values.(i).(j)
      done
    done;
    List.iter
      (fun (tg : Stress_model.target) ->
        let y_tr = Array.sub tg.y 0 !origin in
        let fit = Stress_model.ridge_fit orth { tg with y = y_tr } ~lambda in
        let pred = Stress_model.predict_pnl fit dx in
        let actual =
          let s = ref 0. in
          for i = !origin to hi - 1 do
            s := !s +. tg.y.(i)
          done;
          !s
        in
        add_err tg (pred -. actual))
      targets;
    incr n_windows;
    origin := !origin + step_days
  done;
  let errors =
    Hashtbl.to_seq stats |> List.of_seq
    |> List.map (fun ((kind, tid), (n, sae, sse, sbias)) ->
        {
          kind;
          target_id = tid;
          n_windows = n;
          mae = sae /. float_of_int n;
          rmse = sqrt (sse /. float_of_int n);
          bias = sbias /. float_of_int n;
        })
    |> List.sort (fun a b -> Float.compare b.rmse a.rmse)
  in
  { n_windows = !n_windows; window_days; errors }

type churn_row = {
  target_kind : Stress_model.target_kind;
  target_id : string;
  factor_id : string;
  delta : float;
  se_ratio : float;
}

let beta_churn (a : Stress_model.model) (b : Stress_model.model) =
  if Array.length a.orth.ids <> Array.length b.orth.ids then
    err "validation: churn models have different factor counts";
  if not (Array.for_all2 String.equal a.orth.ids b.orth.ids) then
    err "validation: churn models have different hierarchies";
  let find_fit (m : Stress_model.model) (f : Stress_model.fit) =
    List.find_opt
      (fun (g : Stress_model.fit) ->
        g.target_kind = f.target_kind && String.equal g.target_id f.target_id)
      m.fits
  in
  List.concat_map
    (fun (fb : Stress_model.fit) ->
      match find_fit a fb with
      | None -> []
      | Some fa ->
          Array.to_list fb.beta_orig
          |> List.mapi (fun j beta_b ->
              let delta = beta_b -. fa.beta_orig.(j) in
              let se = fb.se_orig.(j) in
              {
                target_kind = fb.target_kind;
                target_id = fb.target_id;
                factor_id = b.orth.ids.(j);
                delta;
                se_ratio =
                  (if se = 0. then if delta = 0. then 0. else Float.infinity
                   else abs_float delta /. se);
              }))
    b.fits
