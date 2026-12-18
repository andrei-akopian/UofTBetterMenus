(** Date and time utilities for the UofT Dining Menu System.

    All calendar arithmetic is done on proleptic-Gregorian civil days (days since
    1970-01-01), so results never depend on the server's local timezone or DST.
    "Today" is always computed in America/Toronto. *)

(* ---------- Civil-day arithmetic ---------- *)

(** Days since 1970-01-01 for a civil date (Howard Hinnant's algorithm). *)
let days_from_civil (y : int) (m : int) (d : int) : int =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - era * 400 in
  let mp = (m + 9) mod 12 in
  let doy = (153 * mp + 2) / 5 + d - 1 in
  let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy in
  era * 146097 + doe - 719468

(** Inverse of [days_from_civil]. *)
let civil_from_days (z : int) : int * int * int =
  let z = z + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - era * 146097 in
  let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365 in
  let y = yoe + era * 400 in
  let doy = doe - (365 * yoe + yoe / 4 - yoe / 100) in
  let mp = (5 * doy + 2) / 153 in
  let d = doy - (153 * mp + 2) / 5 + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  ((if m <= 2 then y + 1 else y), m, d)

(** 0 = Sunday. 1970-01-01 was a Thursday. *)
let weekday_of_days (z : int) : int = ((z mod 7) + 7 + 4) mod 7

let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month y m =
  match m with
  | 2 -> if is_leap y then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let is_valid_civil y m d =
  y >= 1970 && y <= 9999 && m >= 1 && m <= 12 && d >= 1 && d <= days_in_month y m

(* ---------- Parsing / validation ---------- *)

let clean_date (s : string) : string =
  String.concat "" (String.split_on_char '-' s)

let all_digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

(** Strict parser accepting exactly [YYYYMMDD] or [YYYY-MM-DD] that names a real
    calendar day. Anything else yields [None]. *)
let parse_date_strict (s : string) : (int * int * int) option =
  let compact =
    match String.length s with
    | 8 -> Some s
    | 10 when s.[4] = '-' && s.[7] = '-' ->
      Some (String.sub s 0 4 ^ String.sub s 5 2 ^ String.sub s 8 2)
    | _ -> None
  in
  match compact with
  | Some c when all_digits c ->
    let y = int_of_string (String.sub c 0 4)
    and m = int_of_string (String.sub c 4 2)
    and d = int_of_string (String.sub c 6 2) in
    if is_valid_civil y m d then Some (y, m, d) else None
  | _ -> None

(** Canonical [YYYY-MM-DD] form of a valid date string, or [None]. Use this at
    every trust boundary: the result is safe for URLs, cache keys and file names. *)
let normalize_date_opt (s : string) : string option =
  Option.map (fun (y, m, d) -> Printf.sprintf "%04d-%02d-%02d" y m d) (parse_date_strict s)

let is_valid_date (s : string) : bool = parse_date_strict s <> None

(* ---------- Toronto "now" ---------- *)

(** Current wall-clock time in Toronto, independent of server TZ.
    DST: second Sunday of March 02:00 EST to first Sunday of November 02:00 EDT. *)
let toronto_now () : Unix.tm =
  let now = Unix.time () in
  let year = (Unix.gmtime now).Unix.tm_year + 1900 in
  let nth_sunday y m n =
    let first = weekday_of_days (days_from_civil y m 1) in
    1 + ((7 - first) mod 7) + 7 * (n - 1)
  in
  let epoch y m d h_utc =
    float_of_int (days_from_civil y m d) *. 86400.0 +. float_of_int h_utc *. 3600.0
  in
  (* DST starts 02:00 EST = 07:00 UTC; ends 02:00 EDT = 06:00 UTC *)
  let dst_start = epoch year 3 (nth_sunday year 3 2) 7 in
  let dst_end = epoch year 11 (nth_sunday year 11 1) 6 in
  let offset = if now >= dst_start && now < dst_end then -4.0 else -5.0 in
  Unix.gmtime (now +. offset *. 3600.0)

let toronto_hour_float () : float =
  let tm = toronto_now () in
  float_of_int tm.Unix.tm_hour +. float_of_int tm.Unix.tm_min /. 60.0

let today_days () : int =
  let tm = toronto_now () in
  days_from_civil (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

let get_today_str () : string =
  let tm = toronto_now () in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

(* ---------- Relative dates ---------- *)

(** Day count for a date string. Unparseable input falls back to *today*'s
    count; callers that care must validate first with [is_valid_date]. *)
let days_of_string (s : string) : int =
  match parse_date_strict s with
  | Some (y, m, d) -> days_from_civil y m d
  | None -> today_days ()

let shift_date (s : string) (days : int) : string =
  let (y, m, d) = civil_from_days (days_of_string s + days) in
  Printf.sprintf "%04d-%02d-%02d" y m d

(** Date bounds to protect upstream servers from arbitrary scraping *)
let max_past_days = 14
let max_future_days = 14

let days_from_today (date_str : string) : int = days_of_string date_str - today_days ()

(** False for malformed or impossible dates as well as out-of-window ones. *)
let is_date_in_allowed_range (date_str : string) : bool =
  is_valid_date date_str &&
  (let diff = days_from_today date_str in
   diff >= -max_past_days && diff <= max_future_days)

let is_past_limit_reached (date_str : string) : bool =
  days_from_today date_str <= -max_past_days

let is_future_limit_reached (date_str : string) : bool =
  days_from_today date_str >= max_future_days

(** Relative badge (Today/Tomorrow/Yesterday) and display components:
    (badge, day_name, day_short, month_short, day_of_month, year). *)
let format_date_display (date_str : string) : string option * string * string * string * int * string =
  let z = days_of_string date_str in
  let (y, m, d) = civil_from_days z in
  let wd = weekday_of_days z in
  let day_name =
    [| "Sunday"; "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday" |].(wd) in
  let day_name_short = String.sub day_name 0 3 in
  let month_name =
    [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |].(m - 1) in
  let rel_badge =
    match z - today_days () with
    | 0 -> Some "Today"
    | 1 -> Some "Tomorrow"
    | -1 -> Some "Yesterday"
    | _ -> None
  in
  (rel_badge, day_name, day_name_short, month_name, d, string_of_int y)
