(** Upstream client for the UofT FSO menu portal, with in-memory + on-disk caching.

    Policy summary
    - Inputs are validated/canonicalised first (hall, date, meal), so nothing
      user-controlled reaches file names, cache keys or upstream URLs.
    - Empty/missing results are retried at most every [missing_cooldown_seconds]
      (failed requests: [failure_retry_seconds]).
    - Populated data: past days are permanent; today expires after
      [today_cache_ttl_seconds]; future days after [future_cache_ttl_seconds].
    - A refresh that fails or comes back empty never replaces good cached data.
    - Concurrent requests for the same key share one upstream fetch. *)

open Lwt.Infix

include Report_parser

let base_url = "https://fso.ueat.utoronto.ca/FSO/ServiceMenuReport"

(** Future menus expire after 1 day to pick up upstream adjustments *)
let future_cache_ttl_seconds = 86400.0

(** Today's menu may still be amended by the kitchen; re-check every 3 hours *)
let today_cache_ttl_seconds = 10800.0

(** Cooldown for refetching missing / empty menus or hierarchies (10 minutes) *)
let missing_cooldown_seconds = 600.0

(** Retry sooner when the upstream request itself failed (network/5xx) *)
let failure_retry_seconds = 60.0

type 'a entry = { value : 'a; fetched_at : float }

type hierarchy = (string * (string * string) list) list

let menu_memory_cache : (string, Types.meal_menu entry) Hashtbl.t = Hashtbl.create 100
let hierarchy_memory_cache : (string, hierarchy entry) Hashtbl.t = Hashtbl.create 30

(** Time of the last upstream attempt per key; see [has_cooldown_elapsed]. *)
let date_fetch_attempt_cache : (string, float) Hashtbl.t = Hashtbl.create 50
let menu_fetch_attempt_cache : (string, float) Hashtbl.t = Hashtbl.create 100

let has_cooldown_elapsed (cache : (string, float) Hashtbl.t) (key : string) : bool =
  match Hashtbl.find_opt cache key with
  | Some last_time -> (Unix.time () -. last_time) >= missing_cooldown_seconds
  | None -> true

let record_fetch_attempt (cache : (string, float) Hashtbl.t) (key : string) : unit =
  Hashtbl.replace cache key (Unix.time ())

(** Record an attempt that failed at the transport level so the next try comes
    after [failure_retry_seconds] instead of the full cooldown. *)
let record_failed_attempt (cache : (string, float) Hashtbl.t) (key : string) : unit =
  Hashtbl.replace cache key (Unix.time () -. (missing_cooldown_seconds -. failure_retry_seconds))

let is_hierarchy_populated (h : hierarchy) : bool =
  List.exists (fun (_, meals) -> meals <> []) h

(* ---------- In-flight request sharing ---------- *)

let inflight_hierarchy : (string, hierarchy Lwt.t) Hashtbl.t = Hashtbl.create 8
let inflight_menu : (string, Types.meal_menu Lwt.t) Hashtbl.t = Hashtbl.create 8

(** Run [f] once per [key] at a time; concurrent callers await the same result. *)
let share_inflight tbl key (f : unit -> 'a Lwt.t) : 'a Lwt.t =
  match Hashtbl.find_opt tbl key with
  | Some p -> p
  | None ->
    let promise, resolver = Lwt.wait () in
    Hashtbl.replace tbl key promise;
    Lwt.async (fun () ->
      Lwt.catch
        (fun () -> f () >|= fun v -> Hashtbl.remove tbl key; Lwt.wakeup resolver v)
        (fun exn -> Hashtbl.remove tbl key; Lwt.wakeup_exn resolver exn; Lwt.return_unit));
    promise

(* ---------- HTTP ---------- *)

(** Run curl; [None] on any transport/HTTP error or an empty body. Only https is
    allowed, including across redirects, and responses are size-capped. *)
let curl (extra : string list) (url : string) : string option Lwt.t =
  let args =
    [ "curl"; "-s"; "-L"; "--fail"; "--max-time"; "8"; "--max-filesize"; "5000000";
      "--proto"; "=https"; "--proto-redir"; "=https" ] @ extra @ [ url ]
  in
  Lwt.catch
    (fun () ->
       Lwt_process.pread ("", Array.of_list args) >|= fun body ->
       if String.trim body = "" then None else Some body)
    (fun _ -> Lwt.return_none)

let http_get (url : string) : string option Lwt.t = curl [] url

let http_post (url : string) (form_data : string) : string option Lwt.t =
  curl [ "-X"; "POST"; "-d"; form_data ] url

(* ---------- Expiry ---------- *)

(** Whether populated data fetched at [fetched_at] for [date_str] is stale. *)
let is_stale ~(fetched_at : float) (date_str : string) : bool =
  let age = Unix.time () -. fetched_at in
  let d = Date_utils.days_from_today date_str in
  if d > 0 then age > future_cache_ttl_seconds
  else if d = 0 then age > today_cache_ttl_seconds
  else false

let empty_menu ~hall_slug ~date_str ~meal_slug ~available_meals : Types.meal_menu =
  { Types.hall_slug; date_str; meal_slug;
    meal_name = Types.meal_name_of_slug meal_slug;
    menu_id = ""; stations = []; available_meals }

(* ---------- Date hierarchy ---------- *)

let load_hierarchy_disk (date : string) : hierarchy entry option =
  match Disk_cache.date_path (Date_utils.clean_date date) with
  | None -> None
  | Some path ->
    match Disk_cache.read_json path with
    | Some (json, mtime) -> Some { value = Devexpress.hierarchy_of_yojson json; fetched_at = mtime }
    | None -> None

let cached_hierarchy (date : string) : hierarchy entry option =
  match Hashtbl.find_opt hierarchy_memory_cache date with
  | Some e -> Some e
  | None ->
    match load_hierarchy_disk date with
    | Some e -> Hashtbl.replace hierarchy_memory_cache date e; Some e
    | None -> None

(** Fetch the hall/meal hierarchy for a date. [force] skips the freshness check
    (but never the cooldown), and failures keep serving cached data. *)
let fetch_date_hierarchy ?(force : bool = false) (date_str_raw : string) : hierarchy Lwt.t =
  match Date_utils.normalize_date_opt date_str_raw with
  | None -> Lwt.return []
  | Some date ->
    let cached = cached_hierarchy date in
    let cached_value = match cached with Some e -> e.value | None -> [] in
    let fresh =
      match cached with
      | Some e when is_hierarchy_populated e.value -> not (is_stale ~fetched_at:e.fetched_at date)
      | _ -> false
    in
    match Hashtbl.find_opt inflight_hierarchy date with
    | Some pending -> pending
    | None ->
    if (fresh && not force)
       || not (Date_utils.is_date_in_allowed_range date)
       || not (has_cooldown_elapsed date_fetch_attempt_cache date)
    then Lwt.return cached_value
    else begin
      record_fetch_attempt date_fetch_attempt_cache date;
      share_inflight inflight_hierarchy date (fun () ->
        let clean = Date_utils.clean_date date in
        http_get (Printf.sprintf "%s/GetDate?dt=%s" base_url clean) >|= fun html_opt ->
        let parsed =
          match html_opt with
          | None -> None
          | Some html ->
            Devexpress.extract_items_info_from_html html
            |> Option.map (fun b64 -> Devexpress.parse_location_hierarchy (Devexpress.tokenize_items_info b64))
        in
        match parsed with
        | Some h when is_hierarchy_populated h ->
          Hashtbl.replace hierarchy_memory_cache date { value = h; fetched_at = Unix.time () };
          (match Disk_cache.date_path clean with
           | Some path -> Disk_cache.write_json path (Devexpress.hierarchy_to_yojson h)
           | None -> ());
          h
        | Some _ ->
          (* Parsed but empty: genuinely unpublished (or layout change). Never
             discard a populated hierarchy for it. *)
          if not (is_hierarchy_populated cached_value) then
            Hashtbl.replace hierarchy_memory_cache date { value = []; fetched_at = Unix.time () };
          cached_value
        | None ->
          record_failed_attempt date_fetch_attempt_cache date;
          cached_value)
    end

(* ---------- Menu lookup ---------- *)

(** Find the menu UUID for a hall and meal on a date.
    Returns ((actual_meal_name * menu_uuid) option, available_meal_names). If the
    hall/meal is missing from the cached hierarchy, one cooldown-gated forced
    refresh is attempted. *)
let find_menu_uuid ~(date_str : string) ~(hall_slug : string) ~(meal_slug : string)
    : ((string * string) option * string list) Lwt.t =
  let hall_opt = Types.find_hall_by_slug hall_slug in
  let hall_entry h =
    match hall_opt with
    | Some hall -> Types.best_location_for_hall hall h
    | None -> None
  in
  let resolve_meal meals =
    let meal_exists pred = List.exists (fun (m, _) -> pred m) meals in
    let find_brunch () =
      List.find_opt (fun (m, _) -> String.lowercase_ascii (String.trim m) = "brunch") meals in
    let direct =
      List.find_opt (fun (m, _) -> Types.meal_slug_of_name m = meal_slug) meals in
    match direct with
    | Some _ -> direct
    | None ->
      (* Weekend/holiday brunch stands in for lunch, or for breakfast when the
         hall lists no breakfast of its own *)
      if meal_slug = "lunch" then find_brunch ()
      else if meal_slug = "breakfast"
           && not (meal_exists (fun m -> Types.meal_slug_of_name m = "breakfast"))
      then find_brunch ()
      else None
  in
  let lookup hierarchy =
    match hall_entry hierarchy with
    | Some (_, meals) -> (resolve_meal meals, List.map fst meals)
    | None -> (None, [])
  in
  fetch_date_hierarchy date_str >>= fun hierarchy ->
  match lookup hierarchy with
  | (Some _, _) as found -> Lwt.return found
  | (None, _) ->
    fetch_date_hierarchy ~force:true date_str >|= lookup

(* ---------- Menus ---------- *)

let load_menu_disk (path : string) : Types.meal_menu entry option =
  match Disk_cache.read_json path with
  | None -> None
  | Some (json, mtime) ->
    match Types.meal_menu_of_yojson json with
    | None -> None
    | Some m ->
      let stations =
        List.stable_sort (fun (a : Types.station_group) (b : Types.station_group) ->
          compare (Types.station_priority a.name) (Types.station_priority b.name)) m.stations in
      Some { value = { m with stations }; fetched_at = mtime }

(** Scrape one meal from upstream. Never touches caches. *)
let scrape_remote_menu ~(hall_slug : string) ~(date_str : string) ~(meal_slug : string)
    : (Types.meal_menu * bool) Lwt.t =
  find_menu_uuid ~date_str ~hall_slug ~meal_slug >>= fun (meal_match, available_meals) ->
  match meal_match with
  | None -> Lwt.return (empty_menu ~hall_slug ~date_str ~meal_slug ~available_meals, true)
  | Some (meal_name, menu_uuid) ->
    http_post (Printf.sprintf "%s/GetReport/%s" base_url menu_uuid) "allergens=&tags=&maycontain="
    >|= fun html_opt ->
    let stations = match html_opt with Some html -> parse_report_html html | None -> [] in
    ({ Types.hall_slug; date_str; meal_slug; meal_name; menu_id = menu_uuid; stations; available_meals },
     html_opt <> None)

let is_usable_cached_menu (m : Types.meal_menu) =
  m.stations <> [] && not (is_unparsed_special_event_menu m)

(** Fetch a meal menu. Invalid hall/date/meal inputs yield an empty menu without
    touching the network or disk. *)
let fetch_meal_menu ~(hall_slug : string) ~(date_str : string) ~(meal_slug : string) : Types.meal_menu Lwt.t =
  let meal_slug = String.lowercase_ascii meal_slug in
  match Types.find_hall_by_slug hall_slug, Date_utils.normalize_date_opt date_str with
  | Some hall, Some date when Types.is_supported_meal_slug meal_slug ->
    let hall_slug = hall.slug and date_str = date in
    let key = Printf.sprintf "%s:%s:%s" date_str hall_slug meal_slug in
    let disk_path =
      Disk_cache.menu_path ~hall_slug ~date_compact:(Date_utils.clean_date date_str) ~meal_slug in
    let empty () = empty_menu ~hall_slug ~date_str ~meal_slug ~available_meals:[] in
    let cached =
      match Hashtbl.find_opt menu_memory_cache key with
      | Some e when is_usable_cached_menu e.value -> Some e
      | mem ->
        match Option.bind disk_path load_menu_disk with
        | Some e when is_usable_cached_menu e.value || mem = None ->
          Hashtbl.replace menu_memory_cache key e; Some e
        | _ -> mem
    in
    let good_cached =
      match cached with Some e when is_usable_cached_menu e.value -> Some e | _ -> None in
    let fallback () =
      match cached with Some e -> e.value | None -> empty () in
    (match good_cached with
     | Some e when not (is_stale ~fetched_at:e.fetched_at date_str) -> Lwt.return e.value
     | _ when Hashtbl.mem inflight_menu key -> Hashtbl.find inflight_menu key
     | _ when not (Date_utils.is_date_in_allowed_range date_str) -> Lwt.return (fallback ())
     | _ when not (has_cooldown_elapsed menu_fetch_attempt_cache key) -> Lwt.return (fallback ())
     | _ ->
       record_fetch_attempt menu_fetch_attempt_cache key;
       share_inflight inflight_menu key (fun () ->
         Lwt.catch
           (fun () ->
              scrape_remote_menu ~hall_slug ~date_str ~meal_slug >|= fun (fresh, transport_ok) ->
              if not transport_ok then record_failed_attempt menu_fetch_attempt_cache key;
              if fresh.stations <> [] then begin
                Hashtbl.replace menu_memory_cache key { value = fresh; fetched_at = Unix.time () };
                (match disk_path with
                 | Some p -> Disk_cache.write_json p (Types.meal_menu_to_yojson fresh)
                 | None -> ());
                fresh
              end else
                match good_cached with
                | Some e -> e.value   (* keep serving the last good copy *)
                | None ->
                  Hashtbl.replace menu_memory_cache key { value = fresh; fetched_at = Unix.time () };
                  fresh)
           (fun _ ->
              record_failed_attempt menu_fetch_attempt_cache key;
              Lwt.return (fallback ()))))
  | _ ->
    Lwt.return (empty_menu ~hall_slug ~date_str ~meal_slug ~available_meals:[])

(** Health heuristic: can we still locate the itemsInfo payload upstream? *)
let check_scraper_health () : bool Lwt.t =
  let clean = Date_utils.clean_date (Date_utils.get_today_str ()) in
  http_get (Printf.sprintf "%s/GetDate?dt=%s" base_url clean) >|= function
  | Some html -> Devexpress.extract_items_info_from_html html <> None
  | None -> false
