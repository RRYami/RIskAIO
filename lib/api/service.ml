(** Run service (P7d/RIS-26). Submits [Run.run_engine] executions as background
    jobs on a [Store.STORE], with cooperative cancellation through the engine's
    [should_cancel] thunk. The [runner] is injectable so tests can drive
    cancellation deterministically without running the engine. Macro stress
    scenarios ([config.stress_macro]) are resolved through the injectable
    [macro_loader] hook (server-side panel loading + fitting in {!Macro_loader})
    and passed to [Run.run_engine] as [~macro_stress]. *)

open Risk_engine

type runner =
  Run.engine_inputs ->
  Config.run_config ->
  should_cancel:(unit -> bool) option ->
  Run.engine_result

type macro_runner =
  Run.engine_inputs ->
  Config.run_config ->
  macro_stress:Run.macro_stress option ->
  should_cancel:(unit -> bool) option ->
  Run.engine_result

let default_macro_runner inputs config ~macro_stress ~should_cancel =
  Run.run_engine inputs config ~macro_stress ~should_cancel ()

type store = {
  create : Job.t -> unit Lwt.t;
  update : Job.t -> unit Lwt.t;
  get : string -> Job.t option Lwt.t;
  list : unit -> Job.t list Lwt.t;
}
(** First-class store (implemented by [Store.Mem] and [Pg]). *)

let of_mem (m : Store.Mem.t) =
  {
    create = Store.Mem.create m;
    update = Store.Mem.update m;
    get = Store.Mem.get m;
    list = (fun () -> Store.Mem.list m);
  }

(* RIS-28 portfolio runs need the live Postgres connection for server-side
   portfolio/market loading. Keep the association outside [Service.t] so the
   record shape stays backward-compatible with existing custom stores/tests. *)
let pg_stores : (store * Pg.t) list ref = ref []

let register_pg store conn = pg_stores := (store, conn) :: !pg_stores

let of_pg (conn : Pg.t) =
  let store =
    {
      create = Pg.create conn;
      update = Pg.update conn;
      get = Pg.get conn;
      list = (fun () -> Pg.list conn);
    }
  in
  register_pg store conn;
  store

type t = {
  store : store;
  macro_loader : Macro_loader.macro_loader;
  flags : (string, bool Atomic.t) Hashtbl.t;
  completions : (string, unit Lwt.t) Hashtbl.t;
  mu : Lwt_mutex.t;
  mutable seq : int;
}

let pg_conn svc =
  List.find_map
    (fun (store, conn) -> if store == svc.store then Some conn else None)
    !pg_stores

(** [macro_loader] supplies the fitted macro model for runs carrying
    [config.stress_macro]. The default (memory store) has no server-side panel
    source, so such runs fail with a clear [config.stress_macro] error. *)
let make ?(macro_loader = Macro_loader.unavailable) store =
  {
    store;
    macro_loader;
    flags = Hashtbl.create 16;
    completions = Hashtbl.create 16;
    mu = Lwt_mutex.create ();
    seq = 0;
  }

let next_id svc =
  Lwt_mutex.with_lock svc.mu (fun () ->
      svc.seq <- svc.seq + 1;
      Lwt.return
        (Printf.sprintf "run-%010.0f-%04d"
           (Unix.gettimeofday () *. 1000.)
           svc.seq))

let flag_of svc id =
  match Hashtbl.find_opt svc.flags id with
  | Some f -> f
  | None ->
      let f = Atomic.make false in
      Hashtbl.replace svc.flags id f;
      f

let resolve_macro macro_loader (job : Job.t) =
  let open Lwt.Infix in
  if job.Job.config.Config.stress_macro = [] then Lwt.return_none
  else
    Lwt.catch
      (fun () ->
        macro_loader job.Job.inputs job.Job.config >>= function
        | Some _ as m -> Lwt.return m
        | None ->
            Lwt.fail
              (Macro_loader.Macro_error
                 "config.stress_macro: macro model was not produced"))
      (fun exn -> Lwt.fail (Macro_loader.wrap_error exn))

let run_job svc macro_loader (job : Job.t) run_fn =
  job.Job.status <- Job.Running;
  let open Lwt.Infix in
  svc.store.update job >>= fun () ->
  Lwt.catch
    (fun () ->
      resolve_macro macro_loader job >>= fun macro_stress ->
      Lwt_preemptive.detach
        (fun () ->
          run_fn job.Job.inputs job.Job.config ~macro_stress
            ~should_cancel:
              (Some (fun () -> Atomic.get (flag_of svc job.Job.id))))
        ()
      >>= fun (res : Run.engine_result) ->
      job.Job.status <- Job.Done;
      job.Job.rows <- List.map Run.as_json res.Run.rows;
      job.Job.pnl <- res.Run.pnl;
      job.Job.diagnostics <- res.Run.diagnostics;
      job.Job.var_limit <- res.Run.var_limit;
      job.Job.finished <- Some (Unix.gettimeofday ());
      svc.store.update job)
    (function
      | Run.Engine_cancelled _ ->
          job.Job.status <- Job.Cancelled;
          job.Job.rows <- [];
          job.Job.pnl <- [];
          job.Job.diagnostics <- [];
          job.Job.var_limit <- None;
          job.Job.finished <- Some (Unix.gettimeofday ());
          svc.store.update job
      | exn ->
          job.Job.status <- Job.Failed (Printexc.to_string exn);
          job.Job.rows <- [];
          job.Job.pnl <- [];
          job.Job.diagnostics <- [];
          job.Job.var_limit <- None;
          job.Job.finished <- Some (Unix.gettimeofday ());
          svc.store.update job)

let submit ?runner ?macro_runner ?macro_loader ?entity_id ?portfolio_id
    ?portfolio_settings ?(positions_snapshot = []) ?(instruments_snapshot = [])
    ?input_metadata ?input_hash svc ~inputs ~config =
  let open Lwt.Infix in
  let macro_loader =
    match macro_loader with Some l -> l | None -> svc.macro_loader
  in
  next_id svc >>= fun id ->
  let as_of = inputs.Run.as_of and base_currency = inputs.Run.base_currency in
  let job =
    Job.
      {
        id;
        created = Unix.gettimeofday ();
        finished = None;
        as_of;
        base_currency;
        inputs;
        config;
        status = Job.Queued;
        rows = [];
        pnl = [];
        diagnostics = [];
        var_limit = None;
        entity_id;
        portfolio_id;
        portfolio_settings;
        positions_snapshot;
        instruments_snapshot;
        input_metadata;
        input_hash;
      }
  in
  ignore (flag_of svc id);
  svc.store.create job >>= fun () ->
  let run_fn =
    match (macro_runner, runner) with
    | Some mr, _ -> mr
    | None, Some r ->
        fun inputs config ~macro_stress:_ ~should_cancel ->
          if config.Config.stress_macro <> [] then
            raise
              (Macro_loader.Macro_error
                 "config.stress_macro: injected runner does not accept a \
                  macro_stress model; provide Service.submit ~macro_runner")
          else r inputs config ~should_cancel
    | None, None -> default_macro_runner
  in
  let completion, resolver = Lwt.wait () in
  Hashtbl.replace svc.completions id completion;
  Lwt.async (fun () ->
      Lwt.finalize
        (fun () -> run_job svc macro_loader job run_fn)
        (fun () ->
          Hashtbl.remove svc.completions id;
          Lwt.wakeup_later resolver ();
          Lwt.return_unit));
  Lwt.return job

let get svc id = svc.store.get id
let list svc = svc.store.list ()

let cancel svc id =
  let open Lwt.Infix in
  svc.store.get id >>= function
  | None -> Lwt.fail Not_found
  | Some job -> (
      if not (Job.is_terminal job.Job.status) then
        Atomic.set (flag_of svc id) true;
      svc.store.get id >>= function
      | None -> Lwt.fail Not_found
      | Some j -> Lwt.return j)

(** Poll until the job is terminal (or [timeout_s] elapses). Waits for the final
    store write completion when the job is live so callers polling a
    single-connection Postgres store never overlap a save. *)
let await ?(timeout_s = 120.) ?(poll_s = 0.05) svc id =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec go () =
    let open Lwt.Infix in
    match Hashtbl.find_opt svc.completions id with
    | Some completion -> (
        if Unix.gettimeofday () > deadline then
          Lwt.fail_with ("await timed out for " ^ id)
        else
          Lwt.choose
            [
              (completion >|= fun () -> `Done);
              (Lwt_unix.sleep poll_s >|= fun () -> `Tick);
            ]
          >>= function
          | `Done -> (
              svc.store.get id >>= function
              | None -> Lwt.fail Not_found
              | Some job -> Lwt.return job)
          | `Tick -> go ())
    | None -> (
        svc.store.get id >>= function
        | None -> Lwt.fail Not_found
        | Some job ->
            if Job.is_terminal job.Job.status then Lwt.return job
            else if Unix.gettimeofday () > deadline then
              Lwt.fail_with ("await timed out for " ^ id)
            else Lwt_unix.sleep poll_s >>= go)
  in
  go ()
