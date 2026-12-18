(** Small on-disk JSON cache helpers: atomic writes and path-safe file names. *)

let root = "cache"
let dates_dir = Filename.concat root "dates"
let menus_dir = Filename.concat root "menus"

let ensure_dirs () : unit =
  List.iter (fun d ->
    if not (Sys.file_exists d) then (try Unix.mkdir d 0o755 with _ -> ()))
    [ root; dates_dir; menus_dir ]

let () = ensure_dirs ()

(** Only [A-Za-z0-9_-] may become part of a file name, so a user-controlled
    string can never introduce a path separator or ".." segment. *)
let is_safe_component (s : string) : bool =
  s <> "" && String.length s <= 64 &&
  String.for_all (function 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' | '-' -> true | _ -> false) s

let menu_path ~(hall_slug : string) ~(date_compact : string) ~(meal_slug : string) : string option =
  if List.for_all is_safe_component [ hall_slug; date_compact; meal_slug ] then
    Some (Filename.concat menus_dir (Printf.sprintf "%s_%s_%s.json" date_compact hall_slug meal_slug))
  else None

let date_path (date_compact : string) : string option =
  if is_safe_component date_compact then
    Some (Filename.concat dates_dir (date_compact ^ ".json"))
  else None

let tmp_counter = ref 0

(** Write to a temp file in the same directory, then rename: readers never see a
    half-written file, and a crash mid-write leaves the old file intact. *)
let write_json (path : string) (json : Yojson.Safe.t) : unit =
  incr tmp_counter;
  let tmp = Printf.sprintf "%s.%d.%d.tmp" path (Unix.getpid ()) !tmp_counter in
  try
    Yojson.Safe.to_file tmp json;
    Unix.rename tmp path
  with _ -> (try Sys.remove tmp with _ -> ())

(** Parsed JSON plus the file's modification time, or [None] if absent/corrupt. *)
let read_json (path : string) : (Yojson.Safe.t * float) option =
  try
    let mtime = (Unix.stat path).Unix.st_mtime in
    Some (Yojson.Safe.from_file path, mtime)
  with _ -> None
