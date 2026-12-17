(** Non-blocking OTLP/HTTP JSON telemetry emitter for MiniMonitor. *)

open Lwt.Infix

let env_nonempty name =
  match Sys.getenv_opt name with
  | Some v ->
    let trimmed = String.trim v in
    if trimmed = "" then None else Some trimmed
  | None -> None

let normalize_base_url raw =
  let trimmed = String.trim raw in
  let len = String.length trimmed in
  let no_slash =
    if len > 0 && trimmed.[len - 1] = '/' then String.sub trimmed 0 (len - 1) else trimmed
  in
  let suffix = "/v1/logs" in
  let slen = String.length suffix in
  let nlen = String.length no_slash in
  if nlen >= slen && String.sub no_slash (nlen - slen) slen = suffix then
    String.sub no_slash 0 (nlen - slen)
  else
    no_slash

let normalize_date raw =
  let clean = String.concat "" (String.split_on_char '-' (String.trim raw)) in
  if String.length clean = 8 then
    Printf.sprintf "%s-%s-%s"
      (String.sub clean 0 4)
      (String.sub clean 4 2)
      (String.sub clean 6 2)
  else
    raw

let attr_str key value : Yojson.Safe.t =
  `Assoc [
    ("key", `String key);
    ("value", `Assoc [("stringValue", `String value)]);
  ]

let attr_int key value : Yojson.Safe.t =
  `Assoc [
    ("key", `String key);
    ("value", `Assoc [("intValue", `String (string_of_int value))]);
  ]

let build_otlp_log_payload
    ~service_name
    ~host_name
    ~http_method
    ~http_route
    ~http_target
    ~status_code
    ?hall
    ?date
    ?meal
    () : Yojson.Safe.t =
  let now_ns =
    let sec = Unix.gettimeofday () in
    Printf.sprintf "%.0f" (sec *. 1_000_000_000.0)
  in
  let base_attrs = [
    attr_str "http.method" http_method;
    attr_str "http.route" http_route;
    attr_str "http.target" http_target;
    attr_int "http.status_code" status_code;
  ] in
  let with_hall =
    match hall with
    | Some h when h <> "" -> attr_str "dining.hall" (String.lowercase_ascii h) :: base_attrs
    | _ -> base_attrs
  in
  let with_date =
    match date with
    | Some d when d <> "" -> attr_str "dining.date" (normalize_date d) :: with_hall
    | _ -> with_hall
  in
  let log_attrs =
    match meal with
    | Some m when m <> "" -> attr_str "dining.meal" (String.lowercase_ascii m) :: with_date
    | _ -> with_date
  in
  `Assoc [
    ("resourceLogs", `List [
      `Assoc [
        ("resource", `Assoc [
          ("attributes", `List [
            attr_str "service.name" service_name;
            attr_str "host.name" host_name;
          ]);
        ]);
        ("scopeLogs", `List [
          `Assoc [
            ("scope", `Assoc [("name", `String "uoft-better-menus.http")]);
            ("logRecords", `List [
              `Assoc [
                ("timeUnixNano", `String now_ns);
                ("severityNumber", `Int 9);
                ("severityText", `String "INFO");
                ("body", `Assoc [("stringValue", `String (Printf.sprintf "%s %s -> %d" http_method http_route status_code))]);
                ("attributes", `List (List.rev log_attrs));
              ]
            ]);
          ]
        ]);
      ]
    ]);
  ]

type route_info = {
  route : string;
  hall : string option;
  date : string option;
  meal : string option;
}

let classify_target target =
  let path =
    match String.index_opt target '?' with
    | Some idx -> String.sub target 0 idx
    | None -> target
  in
  let segments =
    String.split_on_char '/' path
    |> List.filter (fun s -> s <> "")
  in
  match segments with
  | [] -> { route = "/"; hall = None; date = None; meal = None }
  | ["up"] -> { route = "/up"; hall = None; date = None; meal = None }
  | "static" :: _ -> { route = "/static/**"; hall = None; date = None; meal = None }
  | [hall] ->
    (match Types.find_hall_by_slug hall with
     | Some h -> { route = "/:hall"; hall = Some h.slug; date = None; meal = None }
     | None -> { route = "/:other"; hall = None; date = None; meal = None })
  | [hall; date] ->
    (match Types.find_hall_by_slug hall with
     | Some h -> { route = "/:hall/:date"; hall = Some h.slug; date = Some date; meal = None }
     | None -> { route = "/:other"; hall = None; date = None; meal = None })
  | [hall; date; meal] ->
    (match Types.find_hall_by_slug hall with
     | Some h ->
       let m = Types.meal_slug_of_name meal in
       let meal_opt = if m = "breakfast" || m = "lunch" || m = "dinner" then Some m else None in
       { route = "/:hall/:date/:meal"; hall = Some h.slug; date = Some date; meal = meal_opt }
     | None -> { route = "/:other"; hall = None; date = None; meal = None })
  | _ -> { route = "/:other"; hall = None; date = None; meal = None }

let emit_hit ~http_method ~http_route ~http_target ~status_code ?hall ?date ?meal () =
  match env_nonempty "MINIMONITOR_URL", env_nonempty "MINIMONITOR_TOKEN" with
  | Some raw_url, Some token ->
    let base_url = normalize_base_url raw_url in
    let endpoint = Uri.of_string (base_url ^ "/v1/logs") in
    let service_name = Option.value (env_nonempty "MINIMONITOR_SERVICE_NAME") ~default:"uoft-better-menus" in
    let host_name =
      match env_nonempty "MINIMONITOR_HOST_NAME" with
      | Some h -> h
      | None -> (try Unix.gethostname () with _ -> "uoft-menus-host")
    in
    let payload =
      build_otlp_log_payload
        ~service_name
        ~host_name
        ~http_method
        ~http_route
        ~http_target
        ~status_code
        ?hall
        ?date
        ?meal
        ()
    in
    let body_str = Yojson.Safe.to_string payload in
    let headers = Cohttp.Header.of_list [
      ("Authorization", "Bearer " ^ token);
      ("Content-Type", "application/json");
    ] in
    Lwt.async (fun () ->
      Lwt.catch
        (fun () ->
          Cohttp_lwt_unix.Client.post ~headers ~body:(Cohttp_lwt.Body.of_string body_str) endpoint
          >>= fun (_resp, resp_body) ->
          Cohttp_lwt.Body.drain_body resp_body)
        (fun _exn -> Lwt.return_unit))
  | _ -> ()

let middleware inner_handler request =
  inner_handler request >>= fun response ->
  let target = Dream.target request in
  let info = classify_target target in
  if info.route <> "/static/**" && info.route <> "/up" then begin
    let meth = Dream.method_to_string (Dream.method_ request) in
    let status_code = Dream.status_to_int (Dream.status response) in
    emit_hit
      ~http_method:meth
      ~http_route:info.route
      ~http_target:target
      ~status_code
      ?hall:info.hall
      ?date:info.date
      ?meal:info.meal
      ()
  end;
  Lwt.return response
