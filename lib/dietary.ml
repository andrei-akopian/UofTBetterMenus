(** Allergen and dietary tag *inference* from dish names.

    These are heuristics over a name alone, so every rule is biased toward the
    safe direction: allergens over-flag (a false warning costs nothing), while
    positive dietary claims (Vegetarian/Vegan/Halal) are only made when the name
    gives positive evidence and contains nothing contradicting it. *)

let has_word = Types.has_word
let contains_sub = Types.contains_sub

let any_word lower words = List.exists (has_word lower) words
let any_sub lower subs = List.exists (contains_sub lower) subs

(** Words that mean the dish contains meat, poultry, or seafood. *)
let animal_flesh_words = [
  "chicken"; "beef"; "pork"; "ham"; "bacon"; "turkey"; "lamb"; "veal"; "duck";
  "sausage"; "pepperoni"; "salami"; "bologna"; "meatball"; "meatloaf"; "steak";
  "ribs"; "brisket"; "prosciutto"; "chorizo"; "hotdog";
  "fish"; "tuna"; "salmon"; "cod"; "tilapia"; "haddock"; "anchovy"; "anchovies";
  "shrimp"; "crab"; "surimi"; "lobster"; "clam"; "mussel"; "scallop"; "calamari";
  "oyster"; "meat"; "gelatin"; "caesar";
]

(** Explicit plant-based markers; these override the meat check
    ("Vegan Sausage", "Plant-Based Chicken"). *)
let plant_based_markers = [ "vegan"; "plant-based"; "plant based"; "meatless"; "meat-free" ]

let infer_allergens_and_tags (dish_name : string) : string list * string list =
  let lower = String.lowercase_ascii dish_name in
  let allergens = ref [] and tags = ref [] in
  let add_al a = if not (List.mem a !allergens) then allergens := a :: !allergens in
  let add_tg t = if not (List.mem t !tags) then tags := t :: !tags in
  let flag a words subs = if any_word lower words || any_sub lower subs then add_al a in

  flag "Egg" [ "egg"; "omelet"; "omelette"; "mayo"; "mayonnaise"; "aioli"; "frittata"; "quiche"; "custard"; "meringue" ] [];
  flag "Dairy"
    [ "milk"; "cheese"; "butter"; "cream"; "feta"; "cheddar"; "parmesan"; "mozzarella"; "yogurt";
      "yoghurt"; "custard"; "pudding"; "alfredo"; "latte"; "ricotta"; "paneer"; "queso"; "cheesecake";
      "gratin"; "ranch"; "tzatziki"; "whey" ] [ "ice cream" ];
  flag "Fish" [ "fish"; "tuna"; "salmon"; "cod"; "tilapia"; "haddock"; "anchovy"; "anchovies"; "caesar" ] [];
  flag "Shellfish" [ "shrimp"; "surimi"; "crab"; "lobster"; "clam"; "mussel"; "scallop"; "oyster"; "calamari" ] [];
  flag "Peanut" [ "peanut"; "satay" ] [];
  flag "Tree Nuts"
    [ "almond"; "walnut"; "pecan"; "cashew"; "pistachio"; "hazelnut"; "pesto"; "praline"; "nutella"; "marzipan" ] [];
  flag "Sesame" [ "sesame"; "tahini"; "hummus"; "falafel" ] [];
  flag "Soy" [ "tofu"; "soy"; "soya"; "edamame"; "tempeh"; "miso"; "teriyaki"; "tamari" ] [];
  flag "Gluten"
    [ "wheat"; "gluten"; "pizza"; "pasta"; "bread"; "cookie"; "cake"; "brownie"; "cracker"; "burger";
      "noodle"; "spaghetti"; "penne"; "macaroni"; "lasagna"; "bun"; "wrap"; "tortilla"; "bagel";
      "couscous"; "pita"; "naan"; "waffle"; "pancake"; "muffin"; "croissant"; "toast"; "dumpling";
      "sandwich"; "pie"; "crumble"; "breaded"; "battered"; "fried"; "barley"; "seitan"; "cereal";
      "granola"; "biscuit"; "scone"; "pastry"; "donut"; "doughnut" ] [];
  flag "Pork" [ "pork"; "ham"; "bacon"; "salami"; "pepperoni"; "bologna"; "prosciutto"; "chorizo"; "sausage"; "lard" ] [];

  let explicit_plant_based = any_sub lower plant_based_markers in
  let has_flesh = any_word lower animal_flesh_words in
  if explicit_plant_based then begin
    add_tg "Vegan"; add_tg "Vegetarian"
  end else if not has_flesh
       && any_word lower [ "veggie"; "vegetarian"; "salad"; "tofu"; "cheese"; "fruit"; "vegetable"; "vegetables" ] then
    add_tg "Vegetarian";
  (* Halal status cannot be derived from ingredients; only repeat what the
     menu itself states. *)
  if has_word lower "halal" then add_tg "Halal";

  (List.rev !allergens, List.rev !tags)
