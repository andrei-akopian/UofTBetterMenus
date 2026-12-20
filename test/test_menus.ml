(** Automated Unit Tests for UofT Better Menus *)

open Menu_lib

let assert_bool msg b =
  if not b then (
    Printf.eprintf "Assertion failed: %s\n" msg;
    exit 1
  ) else
    Printf.printf "  ✓ %s\n" msg

let assert_string_contains msg str sub =
  if not (Types.contains_sub str sub) then (
    Printf.eprintf "Assertion failed: %s (expected '%s' in string of length %d)\n" msg sub (String.length str);
    exit 1
  ) else
    Printf.printf "  ✓ %s\n" msg

let assert_string_does_not_contain msg str sub =
  if Types.contains_sub str sub then (
    Printf.eprintf "Assertion failed: %s (unexpected substring '%s' found in string)\n" msg sub;
    exit 1
  ) else
    Printf.printf "  ✓ %s\n" msg

let test_date_utils () =
  Printf.printf "Testing Date_utils...\n";
  let today = Date_utils.get_today_str () in
  let tomorrow = Date_utils.shift_date today 1 in
  let yesterday = Date_utils.shift_date today (-1) in

  assert_bool "days_from_today for today is 0" (Date_utils.days_from_today today = 0);
  assert_bool "days_from_today for tomorrow is 1" (Date_utils.days_from_today tomorrow = 1);
  assert_bool "days_from_today for yesterday is -1" (Date_utils.days_from_today yesterday = -1);

  assert_bool "today is within allowed range" (Date_utils.is_date_in_allowed_range today);
  assert_bool "tomorrow is within allowed range" (Date_utils.is_date_in_allowed_range tomorrow);
  assert_bool "today is not past limit" (not (Date_utils.is_past_limit_reached today));
  assert_bool "today is not future limit" (not (Date_utils.is_future_limit_reached today));

  let future_14 = Date_utils.shift_date today 14 in
  assert_bool "+14 is future limit reached" (Date_utils.is_future_limit_reached future_14);

  let past_14 = Date_utils.shift_date today (-14) in
  assert_bool "-14 is past limit reached" (Date_utils.is_past_limit_reached past_14);

  let (badge, _, _, _, _, _) = Date_utils.format_date_display today in
  assert_bool "today rel_badge is Today" (badge = Some "Today");

  let (badge_tom, _, _, _, _, _) = Date_utils.format_date_display tomorrow in
  assert_bool "tomorrow rel_badge is Tomorrow" (badge_tom = Some "Tomorrow");

  let (badge_yest, _, _, _, _, _) = Date_utils.format_date_display yesterday in
  assert_bool "yesterday rel_badge is Yesterday" (badge_yest = Some "Yesterday")

let test_navigation_buttons () =
  Printf.printf "\nTesting Day Switcher Navigation Buttons...\n";
  let hall_slug = "new-college" in
  let today = Date_utils.get_today_str () in
  let meal_slug = "lunch" in

  (* Day switcher on today: prev_day_available = true, next_day_available = true *)
  let switcher_html = Views.render_day_switcher ~hall_slug ~date_str:today ~meal_slug ~prev_day_available:true ~next_day_available:true () in
  assert_string_contains "day-btn-prev is present" switcher_html "day-btn-prev";
  assert_string_contains "day-btn-next is present" switcher_html "day-btn-next";
  assert_string_contains "Next Day label is visible" switcher_html "Next Day";
  assert_string_contains "Prev Day label is visible" switcher_html "Prev Day";
  assert_string_does_not_contain "No placeholder when both available" switcher_html "day-btn-placeholder";

  (* When at future limit: next_day_available = false *)
  let at_limit_html = Views.render_day_switcher ~hall_slug ~date_str:today ~meal_slug ~prev_day_available:true ~next_day_available:false () in
  assert_string_contains "day-btn-prev is present when next is limited" at_limit_html "day-btn-prev";
  assert_string_contains "placeholder is present when next is limited" at_limit_html "day-btn-placeholder";
  assert_string_does_not_contain "day-btn-next is omitted when next is limited" at_limit_html "day-btn-next"

let test_today_missing_menu_parity () =
  Printf.printf "\nTesting Missing Menu Status Parity for Today...\n";
  let hall = List.hd Types.dining_halls in
  let today = Date_utils.get_today_str () in
  let empty_menu = {
    Types.hall_slug = hall.slug;
    date_str = today;
    meal_slug = "lunch";
    meal_name = "Lunch";
    menu_id = "";
    stations = [];
    available_meals = ["Breakfast"];
  } in
  let html = Views.render_main_menu ~menu:empty_menu ~active_hall:hall ~prev_day_available:true ~next_day_available:true () in

  (* Must show specialized Today heading *)
  assert_string_contains "Contains Today's Lunch Menu Not Yet Published" html "Today's Lunch Menu Not Yet Published";
  assert_string_contains "Explains dining hall delay" html "Dining halls sometimes publish schedules late";
  assert_string_contains "Mentions 10-minute re-check" html "10 minutes";
  assert_string_contains "Provides Refresh Menu action" html "Refresh Menu";

  (* Must NOT suggest View Today's Menu when on today *)
  assert_string_does_not_contain "Does NOT contain View Today's Menu link" html "View Today's Menu";
  assert_string_does_not_contain "Does NOT contain View Today's Menu link escaped" html "View Today&#39;s Menu";
  assert_string_does_not_contain "Does NOT contain View Today's Active Menu link" html "View Today's Active Menu";

  (* Must show other available meals for today if any *)
  assert_string_contains "Shows other meals posted for this date" html "Other meals posted for this date";
  assert_string_contains "Shows Breakfast option pill" html "View Breakfast";

  (* Must show alternative dining halls *)
  assert_string_contains "Shows other dining halls section" html "Check other dining halls";
  assert_string_contains "Shows Chestnut link" html "Chestnut";
  assert_string_contains "Shows CampusOne link" html "CampusOne"

let test_tomorrow_missing_menu_parity () =
  Printf.printf "\nTesting Missing Menu Status Parity for Tomorrow...\n";
  let hall = List.hd Types.dining_halls in
  let today = Date_utils.get_today_str () in
  let tomorrow = Date_utils.shift_date today 1 in
  let empty_menu = {
    Types.hall_slug = hall.slug;
    date_str = tomorrow;
    meal_slug = "dinner";
    meal_name = "Dinner";
    menu_id = "";
    stations = [];
    available_meals = [];
  } in
  let html = Views.render_main_menu ~menu:empty_menu ~active_hall:hall ~prev_day_available:true ~next_day_available:true () in

  assert_string_contains "Contains Tomorrow's Dinner Menu Not Yet Available" html "Tomorrow's Dinner Menu Not Yet Available";
  assert_string_contains "Mentions Return to Today's Menu" html "Return to Today's Menu";
  assert_string_contains "Mentions Check Again" html "Check Again"

let test_future_missing_menu_parity () =
  Printf.printf "\nTesting Missing Menu Status Parity for Future Days...\n";
  let hall = List.hd Types.dining_halls in
  let today = Date_utils.get_today_str () in
  let future_date = Date_utils.shift_date today 5 in
  let empty_menu = {
    Types.hall_slug = hall.slug;
    date_str = future_date;
    meal_slug = "lunch";
    meal_name = "Lunch";
    menu_id = "";
    stations = [];
    available_meals = [];
  } in
  let html = Views.render_main_menu ~menu:empty_menu ~active_hall:hall ~prev_day_available:true ~next_day_available:true () in

  assert_string_contains "Contains Not Yet Published for day" html "Not Yet Published";
  assert_string_contains "Contains Return to Today's Menu" html "Return to Today's Menu"

let test_past_missing_menu_parity () =
  Printf.printf "\nTesting Missing Menu Status Parity for Past Days...\n";
  let hall = List.hd Types.dining_halls in
  let today = Date_utils.get_today_str () in
  let yesterday = Date_utils.shift_date today (-1) in
  let empty_yesterday = {
    Types.hall_slug = hall.slug;
    date_str = yesterday;
    meal_slug = "lunch";
    meal_name = "Lunch";
    menu_id = "";
    stations = [];
    available_meals = [];
  } in
  let yest_html = Views.render_main_menu ~menu:empty_yesterday ~active_hall:hall ~prev_day_available:true ~next_day_available:true () in
  assert_string_contains "Contains No Archived Menu for Yesterday" yest_html "No Archived Menu for Yesterday";

  let past_date = Date_utils.shift_date today (-5) in
  let empty_past = {
    Types.hall_slug = hall.slug;
    date_str = past_date;
    meal_slug = "lunch";
    meal_name = "Lunch";
    menu_id = "";
    stations = [];
    available_meals = [];
  } in
  let past_html = Views.render_main_menu ~menu:empty_past ~active_hall:hall ~prev_day_available:true ~next_day_available:true () in
  assert_string_contains "Contains No Menu Archived for" past_html "No Menu Archived for"

let test_special_event_report_format () =
  Printf.printf "\nTesting Special Event Menu Parsing...\n";
  let blank_nutrition = List.init 12 (fun _ -> "") in
  let full_nutrition = ["120"; "4.00"; "1.00"; "0"; "250"; "20.00"; "2.0"; "5.00"; "4.00"; "0.0"; "20"; "1.00"] in
  let row ~name ~line_id ~portion ~nutrition =
    let nutrition_cells =
      nutrition
      |> List.map (fun value -> Printf.sprintf {|<td class="nutCell">%s</td>|} value)
      |> String.concat ""
    in
    Printf.sprintf
      {|<tr><td class="description" onclick="MenuItemClick(this, '%s', 'menu-test', '%s')">%s</td><td class="uom">%s</td>%s</tr>|}
      name line_id name portion nutrition_cells
  in
  let html = Printf.sprintf {|<table>
    <tr><td class="courseHeader">Special Event</td></tr>
    %s
    %s
    %s
    %s
    %s
    %s
    %s
    %s
    %s
    </table>|}
    (row ~name:"Winter Wonderland Festive Dinner Buffet" ~line_id:"title" ~portion:"" ~nutrition:blank_nutrition)
    (row ~name:"~" ~line_id:"separator-1" ~portion:"" ~nutrition:blank_nutrition)
    (row ~name:"Cold Selections" ~line_id:"cold-heading" ~portion:"" ~nutrition:blank_nutrition)
    (row ~name:"- Baby Mixed Greens" ~line_id:"greens" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"- Assorted Cured Meats" ~line_id:"meats" ~portion:"" ~nutrition:blank_nutrition)
    (row ~name:"Hot Selections" ~line_id:"hot-heading" ~portion:"" ~nutrition:blank_nutrition)
    (row ~name:"- Roast Turkey" ~line_id:"turkey" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Sweet Table" ~line_id:"dessert-heading" ~portion:"" ~nutrition:blank_nutrition)
    (row ~name:"- Yule Log" ~line_id:"yule-log" ~portion:"" ~nutrition:blank_nutrition)
  in
  let groups = Api_client.parse_report_html html in
  assert_bool
    "event title and subsection rows become section headers, not dish cards"
    (List.map (fun (group : Types.station_group) -> group.name) groups =
     ["Winter Wonderland Festive Dinner Buffet"; "Cold Selections"; "Hot Selections"; "Sweet Table"]);
  let cold = List.find (fun (group : Types.station_group) -> group.name = "Cold Selections") groups in
  assert_bool
    "event bullet rows are cleaned and retained as dishes"
    (List.map (fun (dish : Types.dish) -> dish.name) cold.dishes = ["Baby Mixed Greens"; "Assorted Cured Meats"]);
  assert_bool
    "nutritionless event dishes do not get empty nutrition panels"
    ((List.nth cold.dishes 1).nutrition = None);
  assert_bool
    "event separators are discarded"
    (not (List.exists (fun (group : Types.station_group) ->
       List.exists (fun (dish : Types.dish) -> dish.name = "~") group.dishes
     ) groups));
  let title_group = List.hd groups in
  assert_bool "event title is an empty heading rather than a dish" (title_group.dishes = []);
  let event_menu = {
    Types.hall_slug = "new-college";
    date_str = Date_utils.get_today_str ();
    meal_slug = "dinner";
    meal_name = "Dinner";
    menu_id = "menu-test";
    stations = groups;
    available_meals = [];
  } in
  let rendered = Views.render_main_menu ~menu:event_menu ~active_hall:(List.hd Types.dining_halls) () in
  assert_string_contains "event title is visible in the menu" rendered "Winter Wonderland Festive Dinner Buffet";
  assert_string_does_not_contain "empty event title has no false item count" rendered "0 items";
  assert_string_does_not_contain "event title is not rendered as a dish card" rendered {|<h3 class="dish-name">Winter Wonderland Festive Dinner Buffet</h3>|};
  assert_bool
    "reparsed event menu is not flagged as a legacy cache"
    (not (Api_client.is_unparsed_special_event_menu event_menu));
  let zero_nutrition = List.init 12 (fun _ -> "0") in
  let ordinary_html = Printf.sprintf {|<table>
    <tr><td class="courseHeader">Grill</td></tr>
    %s %s %s %s %s %s %s %s
    </table>|}
    (row ~name:"Build Your Own Burger" ~line_id:"byo" ~portion:"" ~nutrition:zero_nutrition)
    (row ~name:"Burger 2" ~line_id:"burger-2" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Burger 3" ~line_id:"burger-3" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Burger 4" ~line_id:"burger-4" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Burger 5" ~line_id:"burger-5" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Burger 6" ~line_id:"burger-6" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Burger 7" ~line_id:"burger-7" ~portion:"100g" ~nutrition:full_nutrition)
    (row ~name:"Burger 8" ~line_id:"burger-8" ~portion:"100g" ~nutrition:full_nutrition)
  in
  let ordinary_groups = Api_client.parse_report_html ordinary_html in
  assert_bool
    "isolated zero-nutrition build-your-own item keeps ordinary parsing"
    (List.length ordinary_groups = 1 &&
     (List.hd ordinary_groups).name = "Grill" &&
     List.length (List.hd ordinary_groups).dishes = 8 &&
     (List.hd (List.hd ordinary_groups).dishes).name = "Build Your Own Burger")

let test_legacy_special_event_cache_detection () =
  Printf.printf "\nTesting Legacy Special Event Cache Detection...\n";
  let blank_nutrition = {
    Types.serving = "";
    calories = "";
    fat = "";
    sat_fat = "";
    cholesterol = "";
    sodium = "";
    carbs = "";
    fibre = "";
    sugar = "";
    protein = "";
    vit_c = "";
    calcium = "";
    iron = "";
  } in
  let old_event_dish name = {
    Types.name;
    menu_id = "menu-test";
    line_id = name;
    portion = "";
    station = "Special Event";
    nutrition = Some blank_nutrition;
    allergens = [];
    tags = [];
    image_url = None;
  } in
  let old_event_menu = {
    Types.hall_slug = "new-college";
    date_str = Date_utils.get_today_str ();
    meal_slug = "dinner";
    meal_name = "Dinner";
    menu_id = "menu-test";
    stations = [{
      Types.name = "Special Event";
      dishes = List.map old_event_dish [
        "Winter Wonderland Festive Dinner Buffet";
        "~";
        "Cold Selections";
        "- Mixed Greens";
        "- Cured Meats";
        "Hot Selections";
        "- Roast Turkey";
        "Sweet Table";
      ];
    }];
    available_meals = [];
  } in
  assert_bool
    "old special-event cache with zeroed data is marked for refresh"
    (Api_client.is_unparsed_special_event_menu old_event_menu);
  let ordinary_menu = {
    old_event_menu with
    stations = [{
      Types.name = "Grill";
      dishes = List.map (fun index ->
        let dish = old_event_dish ("Dish " ^ string_of_int index) in
        { dish with
          station = "Grill";
          portion = "100g";
          nutrition = Some { blank_nutrition with calories = "120"; protein = "5.0" };
        }
      ) (List.init 8 Fun.id);
    }];
  } in
  assert_bool
    "ordinary cached menus remain valid"
    (not (Api_client.is_unparsed_special_event_menu ordinary_menu))

let test_cooldown_logic () =
  Printf.printf "\nTesting 10-Minute Cooldown Logic...\n";
  let test_cache = Hashtbl.create 10 in
  let test_key = "20261110:new-college:lunch" in

  assert_bool "initial state has cooldown elapsed" (Api_client.has_cooldown_elapsed test_cache test_key);

  Api_client.record_fetch_attempt test_cache test_key;
  assert_bool "immediately after record, cooldown has NOT elapsed" (not (Api_client.has_cooldown_elapsed test_cache test_key));

  (* Simulate 601 seconds ago *)
  Hashtbl.replace test_cache test_key (Unix.time () -. 601.0);
  assert_bool "after > 600 seconds, cooldown has elapsed" (Api_client.has_cooldown_elapsed test_cache test_key);

  (* Simulate 300 seconds ago (5 minutes) *)
  Hashtbl.replace test_cache test_key (Unix.time () -. 300.0);
  assert_bool "at 5 minutes, cooldown has NOT elapsed" (not (Api_client.has_cooldown_elapsed test_cache test_key))

let test_telemetry () =
  Printf.printf "\nTesting Telemetry OTLP Classification and Payload...\n";
  assert_bool
    "endpoint logging redacts credentials and query parameters"
    (Telemetry.endpoint_for_log
       "https://user:password@monitor.example/base?token=secret#fragment"
     = "https://monitor.example/base?<redacted>#<redacted>");
  assert_bool
    "absolute MiniMonitor HTTP endpoint is accepted"
    (Telemetry.has_http_url_authority "https://monitor.example/v1/logs");
  assert_bool
    "relative MiniMonitor endpoint is rejected"
    (not (Telemetry.has_http_url_authority "monitor.example/v1/logs"));
  assert_bool
    "telemetry log values redact the bearer token"
    (Telemetry.redact_secret ~secret:"secret-token" "Bearer secret-token"
     = "Bearer <redacted>");

  let info = Telemetry.classify_target "/new-college/20261217/lunch?diet=halal" in
  assert_bool "route is /:hall/:date/:meal" (info.route = "/:hall/:date/:meal");
  assert_bool "hall is new-college" (info.hall = Some "new-college");
  assert_bool "date is 20261217" (info.date = Some "20261217");
  assert_bool "meal is lunch" (info.meal = Some "lunch");

  let payload =
    Telemetry.build_otlp_log_payload
      ~service_name:"uoft-better-menus"
      ~host_name:"test-host"
      ~http_method:"GET"
      ~http_route:info.route
      ~http_target:"/new-college/20261217/lunch"
      ~status_code:200
      ?hall:info.hall
      ?date:info.date
      ?meal:info.meal
      ()
  in
  let json_str = Yojson.Safe.to_string payload in
  assert_string_contains "contains dining.hall" json_str "dining.hall";
  assert_string_contains "contains normalized date" json_str "2026-12-17";
  assert_string_contains "contains dining.meal" json_str "dining.meal";
  assert_string_contains "contains http.route" json_str "http.route"

let test_ui_improvements () =
  Printf.printf "\nTesting UI Improvements...\n";
  let hall = List.hd Types.dining_halls in
  let today = Date_utils.get_today_str () in
  let sample_dish = {
    Types.name = "Grilled Chicken";
    menu_id = "m1";
    line_id = "1";
    portion = "1 portion";
    station = "Grill";
    nutrition = Some {
      Types.serving = "100g";
      calories = "250";
      fat = "5";
      sat_fat = "1";
      cholesterol = "70";
      sodium = "300";
      carbs = "0";
      fibre = "0";
      sugar = "0";
      protein = "40";
      vit_c = "0";
      calcium = "0";
      iron = "1";
    };
    allergens = ["Wheat"];
    tags = ["Halal"];
    image_url = None;
  } in
  let menu = {
    Types.hall_slug = hall.slug;
    date_str = today;
    meal_slug = "lunch";
    meal_name = "Lunch";
    menu_id = "m1";
    stations = [
      { Types.name = "Grill"; dishes = [sample_dish] };
      { Types.name = "Salad Stand"; dishes = [sample_dish] };
      { Types.name = "Deli Bar"; dishes = [sample_dish] };
    ];
    available_meals = ["Lunch"];
  } in
  let html = Views.render_main_menu ~menu ~active_hall:hall () in
  assert_string_does_not_contain "No yellow allergen-warning-banner" html "allergen-warning-banner";
  assert_string_contains "Contains unofficial menu notice button" html "This site is unofficial";
  assert_string_contains "Contains official UofT menu link" html "https://fso.ueat.utoronto.ca/FSO/ServiceMenuReport";
  assert_string_contains "Contains show-allergens-toggle unchecked by default" html {|id="show-allergens-toggle"|};
  assert_string_contains "Contains Show inferred allergen tags label" html "Show inferred allergen tags";
  assert_string_does_not_contain "show-allergens-toggle is not checked by default" html {|id="show-allergens-toggle" checked|};
  assert_string_does_not_contain "No JS needed for allergen toggle" html "syncAllergens";
  assert_string_does_not_contain "No station-count tags" html "station-count";
  assert_string_contains "Contains GitHub footer link" html "https://github.com/andrei-akopian/UofTBetterMenus";
  assert_string_contains "Dish cards are keyboard focusable" html {|class="dish-card" tabindex="0"|};
  assert_string_contains "Contains card click handler script" html "is-expanded"

let test_input_validation () =
  Printf.printf "\nTesting strict date / meal validation...\n";
  assert_bool "garbage date rejected" (not (Date_utils.is_date_in_allowed_range "garbage"));
  assert_bool "path traversal date rejected" (not (Date_utils.is_date_in_allowed_range "../../etc/x"));
  assert_bool "impossible date rejected" (Date_utils.normalize_date_opt "2026-02-30" = None);
  assert_bool "month 13 rejected" (Date_utils.normalize_date_opt "20261301" = None);
  assert_bool "compact form canonicalised" (Date_utils.normalize_date_opt "20261217" = Some "2026-12-17");
  assert_bool "leap day accepted" (Date_utils.normalize_date_opt "2024-02-29" = Some "2024-02-29");
  assert_bool "non-leap Feb 29 rejected" (Date_utils.normalize_date_opt "2026-02-29" = None);
  assert_bool "shift across year end" (Date_utils.shift_date "2026-12-31" 1 = "2027-01-01");
  assert_bool "shift across leap day" (Date_utils.shift_date "2024-03-01" (-1) = "2024-02-29");
  assert_bool "only known meals are routable"
    (Types.is_supported_meal_slug "lunch" && not (Types.is_supported_meal_slug "x\"><script>"));
  let menu =
    Lwt_main.run (Api_client.fetch_meal_menu ~hall_slug:"new-college" ~date_str:"../../x" ~meal_slug:"lunch") in
  assert_bool "invalid date yields empty menu without IO" (menu.Types.stations = [])

let test_hall_matching () =
  Printf.printf "\nTesting hall matching...\n";
  let chestnut = Option.get (Types.find_hall_by_slug "chestnut") in
  let campus = Option.get (Types.find_hall_by_slug "campus-one") in
  assert_bool "Chestnut Residence matches chestnut" (Types.hall_matches_location chestnut "Chestnut Residence");
  assert_bool "Campus One (spaced) matches CampusOne" (Types.hall_matches_location campus "Campus One Dining Hall");
  assert_bool "unrelated location rejected" (not (Types.hall_matches_location chestnut "Oak House Dining Hall"));
  let entries = [ ("Chestnut Annex", 1); ("Chestnut Residence", 2) ] in
  assert_bool "exact name beats prefix match"
    (Types.best_location_for_hall chestnut entries = Some ("Chestnut Residence", 2))

let test_station_priority () =
  Printf.printf "\nTesting station priority...\n";
  assert_bool "Pantry is not treated as Pan Station"
    (Types.station_priority "Pantry" > Types.station_priority "Pan Station");
  assert_bool "Spanish station is not a pan station" (Types.station_priority "Spanish Corner" = 55)

let test_dietary_inference () =
  Printf.printf "\nTesting dietary inference safety...\n";
  let al, tg = Dietary.infer_allergens_and_tags "Chicken Salad" in
  assert_bool "chicken salad is not Vegetarian" (not (List.mem "Vegetarian" tg));
  assert_bool "chicken is not auto-Halal" (not (List.mem "Halal" tg));
  ignore al;
  let al, _ = Dietary.infer_allergens_and_tags "Peanut Butter Cookie" in
  assert_bool "peanut flagged as Peanut, not Tree Nuts" (List.mem "Peanut" al && not (List.mem "Tree Nuts" al));
  let al, _ = Dietary.infer_allergens_and_tags "Hamburger" in
  assert_bool "hamburger is not Pork" (not (List.mem "Pork" al));
  let _, tg = Dietary.infer_allergens_and_tags "Vegan Sausage" in
  assert_bool "explicit vegan overrides meat word" (List.mem "Vegan" tg);
  let _, tg = Dietary.infer_allergens_and_tags "Garden Salad" in
  assert_bool "plain salad is Vegetarian" (List.mem "Vegetarian" tg)

let test_devexpress () =
  Printf.printf "\nTesting DevExpress tokenizer...\n";
  let long = String.make 200 'x' in
  (* 0x02 marker, 7-bit length 200 = 0xC8 0x01, then payload *)
  let raw = "\002\200\001" ^ long in
  let toks = Devexpress.tokenize_items_info (Base64.encode_string raw) in
  assert_bool "long (>127) strings decode via 7-bit length" (toks = [ Devexpress.DEStr long ]);
  assert_bool "truncated string does not crash"
    (ignore (Devexpress.tokenize_items_info (Base64.encode_string "\002\200")); true);
  assert_bool "unpadded base64 accepted"
    (Devexpress.tokenize_items_info "AgFh" <> []);
  assert_bool "non-hex uuid rejected" (not (Devexpress.is_uuid "zzzzzzzz-zzzz-zzzz-zzzz-zzzzzzzzzzzz"))

let () =
  Printf.printf "========================================\n";
  Printf.printf "Running UofT Better Menus Test Suite\n";
  Printf.printf "========================================\n\n";
  test_date_utils ();
  test_navigation_buttons ();
  test_today_missing_menu_parity ();
  test_tomorrow_missing_menu_parity ();
  test_future_missing_menu_parity ();
  test_past_missing_menu_parity ();
  test_special_event_report_format ();
  test_legacy_special_event_cache_detection ();
  test_cooldown_logic ();
  test_telemetry ();
  test_ui_improvements ();
  test_input_validation ();
  test_hall_matching ();
  test_station_priority ();
  test_dietary_inference ();
  test_devexpress ();
  Printf.printf "\n========================================\n";
  Printf.printf "All tests passed successfully!\n";
  Printf.printf "========================================\n"
