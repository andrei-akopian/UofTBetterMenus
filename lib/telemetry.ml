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

let log fmt =
  Printf.ksprintf
    (fun message -> Printf.eprintf "[telemetry] %s\n%!" message)
    fmt

let safe_one_line value =
  String.map
    (function '\n' | '\r' | '\t' -> ' ' | c -> c)
    value

let redact_secret ~secret value =
  let secret_length = String.length secret in
  let value_length = String.length value in
  if secret_length = 0 then value
  else
    let output = Buffer.create value_length in
    let rec copy index =
      if index < value_length then
        if index + secret_length <= value_length
           && String.sub value index secret_length = secret
        then begin
          Buffer.add_string output "<redacted>";
          copy (index + secret_length)
        end else begin
          Buffer.add_char output value.[index];
          copy (index + 1)
        end
    in
    copy 0;
    Buffer.contents output

let endpoint_for_log endpoint =
  let fragment_at = String.index_opt endpoint '#' in
  let before_fragment =
    match fragment_at with
    | Some index -> String.sub endpoint 0 index
    | None -> endpoint
  in
  let query_at = String.index_opt before_fragment '?' in
  let visible =
    match query_at with
    | Some index -> String.sub before_fragment 0 index
    | None -> before_fragment
  in
  let query_suffix = if query_at = None then "" else "?<redacted>" in
  let fragment_suffix = if fragment_at = None then "" else "#<redacted>" in
  let visible =
    match String.index_opt visible ':' with
    | Some colon
      when colon + 2 < String.length visible
           && visible.[colon + 1] = '/'
           && visible.[colon + 2] = '/' ->
      let authority_start = colon + 3 in
      let authority_end =
        let rec find_path_start index =
          if index >= String.length visible then String.length visible
          else if visible.[index] = '/' then index
          else find_path_start (index + 1)
        in
        find_path_start authority_start
      in
      (match String.rindex_from_opt visible (authority_end - 1) '@' with
       | Some at when at >= authority_start ->
         String.sub visible 0 authority_start
         ^ String.sub visible (at + 1) (String.length visible - at - 1)
       | _ -> visible)
    | _ -> visible
  in
  safe_one_line (visible ^ query_suffix ^ fragment_suffix)

let has_http_url_authority endpoint =
  let lowered = String.lowercase_ascii endpoint in
  let authority_start =
    if String.length lowered >= 7 && String.sub lowered 0 7 = "http://" then 7
    else if String.length lowered >= 8 && String.sub lowered 0 8 = "https://" then 8
    else 0
  in
  if authority_start = 0 then false
  else
    let rec find_authority_end index =
      if index >= String.length endpoint then String.length endpoint
      else if List.mem endpoint.[index] ['/'; '?'; '#'] then index
      else find_authority_end (index + 1)
    in
    let authority_end = find_authority_end authority_start in
    let authority =
      String.sub endpoint authority_start (authority_end - authority_start)
    in
    let host_port =
      match String.rindex_opt authority '@' with
      | Some at ->
        String.sub authority (at + 1) (String.length authority - at - 1)
      | None -> authority
    in
    host_port <> "" && host_port.[0] <> ':'

type config = {
  endpoint : Uri.t;
  endpoint_log : string;
  token : string;
  service_name : string;
  host_name : string;
}

let load_config () =
  match env_nonempty "MINIMONITOR_URL", env_nonempty "MINIMONITOR_TOKEN" with
  | None, None -> Error "MINIMONITOR_URL and MINIMONITOR_TOKEN are missing"
  | None, Some _ -> Error "MINIMONITOR_URL is missing"
  | Some _, None -> Error "MINIMONITOR_TOKEN is missing"
  | Some raw_url, Some token ->
    let endpoint_url = normalize_base_url raw_url ^ "/v1/logs" in
    if not (has_http_url_authority endpoint_url) then
      Error "MINIMONITOR_URL must be an absolute http(s) URL with a host"
    else
    (try
       let endpoint = Uri.of_string endpoint_url in
       let service_name =
         Option.value (env_nonempty "MINIMONITOR_SERVICE_NAME")
           ~default:"uoft-better-menus"
       in
       let host_name =
         match env_nonempty "MINIMONITOR_HOST_NAME" with
         | Some host -> host
         | None -> (try Unix.gethostname () with _ -> "uoft-menus-host")
       in
       Ok {
         endpoint;
         endpoint_log =
           endpoint_for_log endpoint_url
           |> redact_secret ~secret:token;
         token;
         service_name;
         host_name;
       }
     with _ -> Error "MINIMONITOR_URL could not be parsed as a telemetry endpoint")

(** Log the configured endpoint and authentication state once during startup.
    Never include the bearer token itself in logs. *)
let log_configuration () =
  match load_config () with
  | Ok config ->
    log
      "configuration enabled=true method=POST endpoint=%s content_type=application/json authorization=Bearer token_present=true service.name=%S host.name=%S"
      config.endpoint_log config.service_name config.host_name
  | Error reason ->
    log "configuration enabled=false reason=%s" reason

(** Canonical date for telemetry; malformed values keep a fixed placeholder so
    arbitrary user input can't explode attribute cardinality. *)
let normalize_date raw =
  match Date_utils.normalize_date_opt (String.trim raw) with
  | Some d -> d
  | None -> "invalid"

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
  match load_config () with
  | Ok config ->
    let payload =
      build_otlp_log_payload
        ~service_name:config.service_name
        ~host_name:config.host_name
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
      ("Authorization", "Bearer " ^ config.token);
      ("Content-Type", "application/json");
    ] in
    Lwt.async (fun () ->
      let started_at = Unix.gettimeofday () in
      log
        "request_started method=POST endpoint=%s content_type=application/json authorization=Bearer token_present=true payload_bytes=%d service.name=%S host.name=%S event_method=%s event_route=%s event_status=%d"
        config.endpoint_log (String.length body_str) config.service_name
        config.host_name http_method http_route status_code;
      Lwt.catch
        (fun () ->
          Cohttp_lwt_unix.Client.post
            ~headers
            ~body:(Cohttp_lwt.Body.of_string body_str)
            config.endpoint
          >>= fun (response, response_body) ->
          let response_status =
            response |> Cohttp.Response.status |> Cohttp.Code.code_of_status
          in
          let accepted = response_status >= 200 && response_status < 300 in
          Lwt.catch
            (fun () ->
              Cohttp_lwt.Body.to_string response_body >>= fun response_text ->
              let response_text =
                response_text
                |> redact_secret ~secret:config.token
                |> safe_one_line
                |> fun text ->
                if String.length text > 512 then String.sub text 0 512 ^ "…"
                else text
              in
              log
                "request_completed endpoint=%s response_received=true accepted=%b http_status=%d duration_ms=%.1f response_body=%S"
                config.endpoint_log accepted response_status
                ((Unix.gettimeofday () -. started_at) *. 1000.0) response_text;
              Lwt.return_unit)
            (fun exn ->
              log
                "request_completed endpoint=%s response_received=true accepted=%b http_status=%d duration_ms=%.1f response_body_read_error=%S"
                config.endpoint_log accepted response_status
                ((Unix.gettimeofday () -. started_at) *. 1000.0)
                (Printexc.to_string exn
                 |> redact_secret ~secret:config.token);
              Lwt.return_unit))
        (fun exn ->
          log
            "request_failed endpoint=%s response_received=false accepted=unknown duration_ms=%.1f error=%S"
            config.endpoint_log
            ((Unix.gettimeofday () -. started_at) *. 1000.0)
            (Printexc.to_string exn
             |> redact_secret ~secret:config.token);
          Lwt.return_unit))
  | Error _ -> ()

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
