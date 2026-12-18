(** Parsing of upstream GetReport HTML into stations/dishes, including the
    special-event layout heuristics. Pure: no IO, no caching. *)

(** A GetReport item stays raw until menu-level nutrition quality can select the
    regular or special-event row interpretation. *)
type parsed_report_item = {
  report_name : string;
  report_menu_id : string;
  report_line_id : string;
  report_portion : string;
  report_nutrition_values : string list;
}

type parsed_report_row =
  | Report_station of string
  | Report_item of parsed_report_item

let is_zero_or_missing_nutrient (raw : string) : bool =
  let value = String.trim raw in
  value = "" || value = "-" || value = "–" || value = "—" ||
  try
    let number = String.concat "" (String.split_on_char ',' value) |> float_of_string in
    number = 0.0
  with _ -> false

let nutrition_is_zeroed (values : string list) : bool =
  match values with
  | [] -> true
  | _ ->
    let zeroed = List.length (List.filter is_zero_or_missing_nutrient values) in
    zeroed * 3 >= List.length values * 2

let nutrition_is_blank (values : string list) : bool =
  List.for_all (fun value -> String.trim value = "") values

let nutrition_info_values (n : Types.nutrition_info) : string list =
  [
    n.calories; n.fat; n.sat_fat; n.cholesterol; n.sodium; n.carbs;
    n.fibre; n.sugar; n.protein; n.vit_c; n.calcium; n.iron;
  ]

let dish_nutrition_is_zeroed (nutrition : Types.nutrition_info option) : bool =
  match nutrition with
  | None -> true
  | Some n -> nutrition_is_zeroed (nutrition_info_values n)

let is_special_event_separator (name : string) : bool =
  String.trim name = "~"

let has_special_event_bullet (name : string) : bool =
  let name = String.trim name in
  List.exists (fun prefix -> String.starts_with ~prefix name) ["-"; "–"; "—"; "•"]

let strip_special_event_bullet (name : string) : string =
  let name = String.trim name in
  match List.find_opt (fun prefix -> String.starts_with ~prefix name) ["-"; "–"; "—"; "•"] with
  | Some prefix -> String.trim (String.sub name (String.length prefix) (String.length name - String.length prefix))
  | None -> name

(** Cached reports from the old parser can be identified by their event heading/separator
    rows combined with a high fraction of zeroed nutrition records. *)
let is_unparsed_special_event_menu (menu : Types.meal_menu) : bool =
  let dishes =
    menu.stations
    |> List.concat_map (fun (group : Types.station_group) -> group.dishes)
  in
  let dish_count = List.length dishes in
  let zeroed_count =
    List.filter (fun (dish : Types.dish) -> dish_nutrition_is_zeroed dish.nutrition) dishes
    |> List.length
  in
  let has_unparsed_heading =
    List.exists (fun (dish : Types.dish) ->
      String.trim dish.portion = "" &&
      dish_nutrition_is_zeroed dish.nutrition &&
      not (has_special_event_bullet dish.name) &&
      not (is_special_event_separator dish.name)
    ) dishes
  in
  let has_special_event_station =
    List.exists (fun (group : Types.station_group) ->
      String.lowercase_ascii (String.trim group.name) = "special event"
    ) menu.stations
  in
  has_special_event_station && has_unparsed_heading &&
  dish_count >= 8 && zeroed_count >= 4 && zeroed_count * 4 >= dish_count

(** Parse GetReport HTML string into station_group list sorted by station priority *)
let parse_report_html (html : string) : Types.station_group list =
  let soup = Soup.parse html in
  let tr_nodes = Soup.select "table tr" soup |> Soup.to_list in
  let item_click_pattern =
    Re.Perl.compile_pat "MenuItemClick\\(this,\\s*'([^']*)',\\s*'([^']*)',\\s*'([^']*)'\\)"
  in
  let report_rows =
    List.filter_map (fun tr ->
      match Soup.select_one "td.courseHeader" tr with
      | Some header_td ->
        Some (Report_station (String.trim (Soup.trimmed_texts header_td |> String.concat " ")))
      | None ->
        (match Soup.select_one "td.description" tr with
         | None -> None
         | Some desc_td ->
           let name = String.trim (Soup.trimmed_texts desc_td |> String.concat " ") in
           let onclick = Soup.attribute "onclick" desc_td |> Option.value ~default:"" in
           let menu_id, line_id =
             match Re.exec_opt item_click_pattern onclick with
             | Some g -> (Re.Group.get g 2, Re.Group.get g 3)
             | None -> ("", "")
           in
           let portion =
             match Soup.select_one "td.uom" tr with
             | Some u -> String.trim (Soup.trimmed_texts u |> String.concat " ")
             | None -> ""
           in
           let nutrition_values =
             Soup.select "td[class*='nutCell']" tr
             |> Soup.to_list
             |> List.map (fun td -> String.trim (Soup.trimmed_texts td |> String.concat " "))
           in
           Some (Report_item {
             report_name = name;
             report_menu_id = menu_id;
             report_line_id = line_id;
             report_portion = portion;
             report_nutrition_values = nutrition_values;
           }))
    ) tr_nodes
  in
  let report_items =
    List.filter_map (function Report_item item -> Some item | Report_station _ -> None) report_rows
  in
  let zeroed_item_count =
    List.filter (fun item -> nutrition_is_zeroed item.report_nutrition_values) report_items
    |> List.length
  in
  let item_count = List.length report_items in
  (* Genuine zero values occur in ordinary menus too, so require a broad pattern,
     not a single zero-calorie/build-your-own item. *)
  let is_special_event =
    item_count >= 8 &&
    zeroed_item_count >= 4 &&
    zeroed_item_count * 4 >= item_count
  in
  let is_special_event_heading item =
    is_special_event &&
    String.trim item.report_portion = "" &&
    nutrition_is_blank item.report_nutrition_values &&
    not (has_special_event_bullet item.report_name) &&
    not (is_special_event_separator item.report_name)
  in
  let rec find_special_event_title = function
    | Report_item item :: Report_item separator :: _
      when is_special_event_heading item &&
           is_special_event_separator separator.report_name ->
      Some item.report_name
    | _ :: rest -> find_special_event_title rest
    | [] -> None
  in
  let special_event_title = find_special_event_title report_rows in
  let groups = ref [] in
  let current_station = ref "Featured Items" in
  let current_dishes = ref [] in
  let flush_station () =
    if !current_dishes <> [] then (
      groups := { Types.name = !current_station; dishes = List.rev !current_dishes } :: !groups;
      current_dishes := []
    )
  in
  let make_dish item =
    let dish_name =
      if is_special_event then strip_special_event_bullet item.report_name
      else item.report_name
    in
    let nut_values = Array.of_list item.report_nutrition_values in
    let get_val idx = if idx < Array.length nut_values then nut_values.(idx) else "-" in
    let nut_info =
      if Array.length nut_values >= 5 && not (nutrition_is_blank item.report_nutrition_values) then
        Some {
          Types.serving = item.report_portion;
          calories = get_val 0;
          fat = get_val 1;
          sat_fat = get_val 2;
          cholesterol = get_val 3;
          sodium = get_val 4;
          carbs = get_val 5;
          fibre = get_val 6;
          sugar = get_val 7;
          protein = get_val 8;
          vit_c = get_val 9;
          calcium = get_val 10;
          iron = get_val 11;
        }
      else None
    in
    if dish_name = "" then None
    else
      let inferred_al, inferred_tg = Dietary.infer_allergens_and_tags dish_name in
      let img = Photos.resolve_dish_photo dish_name in
      Some {
        Types.name = dish_name;
        menu_id = item.report_menu_id;
        line_id = item.report_line_id;
        portion = item.report_portion;
        station = !current_station;
        nutrition = nut_info;
        allergens = inferred_al;
        tags = inferred_tg;
        image_url = Some img;
      }
  in
  List.iter (function
    | Report_station station ->
      flush_station ();
      if station <> "" then current_station := station
    | Report_item item ->
      let name = String.trim item.report_name in
      if is_special_event && is_special_event_separator name then
        flush_station ()
      else if is_special_event_heading item then (
        flush_station ();
        (match special_event_title with
         | Some title when name = title && not (List.exists (fun (group : Types.station_group) -> group.name = title) !groups) ->
           groups := { Types.name = title; dishes = [] } :: !groups
         | _ -> ());
        current_station := name
      ) else
        match make_dish item with
        | Some dish -> current_dishes := dish :: !current_dishes
        | None -> ()
  ) report_rows;
  flush_station ();
  let raw_groups = List.rev !groups in
  (* Sort station groups by priority: Entrees/Pan first, Grill/Deli/Salad/Dessert bottom *)
  List.sort (fun (a : Types.station_group) (b : Types.station_group) ->
    compare (Types.station_priority a.name) (Types.station_priority b.name)
  ) raw_groups
