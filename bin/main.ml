(** Dream Web Server for UofT Dining Menu System *)

open Lwt.Infix
open Menu_lib

(* Toronto time. Breakfast ~7-11, lunch ~11-14, dinner ~17-21.
   Gaps pick the nearest upcoming/most relevant meal: before 11 -> breakfast,
   11 to 15:30 -> lunch (covers the 14-17 gap's first half), after that -> dinner. *)
let get_current_meal_slug () : string =
  let h = Date_utils.toronto_hour_float () in
  if h < 11.0 then "breakfast"
  else if h < 15.5 then "lunch"
  else "dinner"

let port =
  match Option.bind (Sys.getenv_opt "PORT") int_of_string_opt with
  | Some p when p > 0 && p < 65536 -> p
  | _ -> 8080

(* ---------- Shared error pages ---------- *)

let hall_not_found ~message =
  Dream.respond ~status:`Not_Found
    (Views.render_error_page
       ~title:"Dining Hall Not Found | UofT Dining"
       ~icon:"🏛️" ~heading:"Dining Hall Not Found" ~message ())

let hall_not_found_for hall =
  hall_not_found
    ~message:(Printf.sprintf
      "We couldn't find a dining hall matching '%s'. Please select from New College, Chestnut, CampusOne, or Oak House." hall)

let today_link hall =
  (Printf.sprintf "/%s/%s/%s" hall (Date_utils.get_today_str ()) (get_current_meal_slug ()), "View Today's Menu")

let date_unavailable ~hall ~message =
  Dream.respond ~status:`Not_Found
    (Views.render_error_page
       ~title:"Date Out of Range | UofT Dining"
       ~icon:"📅" ~heading:"Date Outside Archive Range" ~message
       ~primary_link:(today_link hall) ())

let invalid_date hall =
  date_unavailable ~hall
    ~message:"That doesn't look like a valid date. Use the form YYYY-MM-DD, for example 2026-12-17."

let out_of_range hall =
  date_unavailable ~hall
    ~message:"Online menu lookups are restricted to the past 14 days and next 14 days to protect university infrastructure from automated scraping."

let invalid_meal hall date =
  Dream.respond ~status:`Not_Found
    (Views.render_error_page
       ~title:"Meal Not Found | UofT Dining"
       ~icon:"🍽️" ~heading:"Meal Not Found"
       ~message:"We only list breakfast, lunch and dinner."
       ~primary_link:(Printf.sprintf "/%s/%s/%s" hall date (get_current_meal_slug ()), "View Menu")
       ())

(** Validate the hall and date path parameters. Calls [k] with the canonical hall
    and canonical (YYYY-MM-DD) date, or responds with the appropriate error. *)
let with_hall_and_date request k =
  let hall_param = Dream.param request "hall" in
  match Types.find_hall_by_slug hall_param with
  | None -> hall_not_found_for hall_param
  | Some hall ->
    (match Date_utils.normalize_date_opt (Dream.param request "date") with
     | None -> invalid_date hall.slug
     | Some date ->
       if Date_utils.is_date_in_allowed_range date then k hall date
       else out_of_range hall.slug)

let menu_unavailable ~hall_slug ~date_str ~meal_slug =
  let today = Date_utils.get_today_str () in
  let is_today = Date_utils.clean_date date_str = Date_utils.clean_date today in
  Dream.respond ~status:`Service_Unavailable
    (Views.render_error_page
       ~title:"Menu Service Unavailable | UofT Dining"
       ~icon:"📡"
       ~heading:"Menu Service Temporarily Unavailable"
       ~message:"The official UofT Food Services Online portal is temporarily unreachable or undergoing maintenance. Please try again in a few moments."
       ~primary_link:(Printf.sprintf "/%s/%s/%s" hall_slug date_str meal_slug, "Retry Menu")
       ~secondary_link:
         (if is_today then None
          else Some (Printf.sprintf "/%s/%s/%s" hall_slug today meal_slug, "Return to Today's Menu"))
       ())

let () =
  (* Initialize photo bindings on startup *)
  Photos.init_photos_from_file ();
  Telemetry.log_configuration ();

  Dream.run ~interface:"0.0.0.0" ~port
  @@ Dream.logger
  @@ Telemetry.middleware
  @@ Dream.router [
    (* Static assets (CSS, photos, etc.) *)
    Dream.get "/static/**" (Dream.static "static");

    (* Health check endpoint for orchestrators (Fly.io, Railway, Kubernetes) *)
    Dream.get "/up" (fun _request -> Dream.respond "OK");
    Dream.head "/up" (fun _request -> Dream.empty `OK);
    Dream.head "/" (fun _request -> Dream.empty `OK);

    (* Landing page with dining hall selection buttons *)
    Dream.get "/" (fun _request ->
      Dream.html (Views.render_landing_page ~today:(Date_utils.get_today_str ())));

    (* /hall -> redirect to today's current meal *)
    Dream.get "/:hall" (fun request ->
      let hall_param = Dream.param request "hall" in
      match Types.find_hall_by_slug hall_param with
      | None ->
        hall_not_found
          ~message:(Printf.sprintf
            "We couldn't find a dining hall matching '%s'. UofT has 4 residential dining halls: New College, Chestnut, CampusOne, and Oak House." hall_param)
      | Some hall ->
        Dream.redirect request
          (Printf.sprintf "/%s/%s/%s" hall.slug (Date_utils.get_today_str ()) (get_current_meal_slug ())));

    (* /hall/date -> infer the current meal *)
    Dream.get "/:hall/:date" (fun request ->
      with_hall_and_date request (fun hall date ->
        Dream.redirect request (Printf.sprintf "/%s/%s/%s" hall.slug date (get_current_meal_slug ()))));

    (* Primary view: /hall/date/meal. Non-canonical spellings of hall/date/meal
       are redirected so each page has exactly one URL (and one cache key). *)
    Dream.get "/:hall/:date/:meal" (fun request ->
      with_hall_and_date request (fun active_hall date_str ->
        let meal_param = Dream.param request "meal" in
        let meal_slug = String.lowercase_ascii meal_param in
        if not (Types.is_supported_meal_slug meal_slug) then invalid_meal active_hall.slug date_str
        else if Dream.param request "hall" <> active_hall.slug
             || Dream.param request "date" <> date_str
             || meal_param <> meal_slug
        then Dream.redirect request (Printf.sprintf "/%s/%s/%s" active_hall.slug date_str meal_slug)
        else
          let hall_slug = active_hall.slug in
          Lwt.catch
            (fun () ->
               let prev_day_available = not (Date_utils.is_past_limit_reached date_str) in
               let next_day_available = not (Date_utils.is_future_limit_reached date_str) in
               Api_client.fetch_meal_menu ~hall_slug ~date_str ~meal_slug >>= fun menu ->
               Dream.html (Views.render_main_menu ~menu ~active_hall ~prev_day_available ~next_day_available ()))
            (fun _exn -> menu_unavailable ~hall_slug ~date_str ~meal_slug)));
  ]
