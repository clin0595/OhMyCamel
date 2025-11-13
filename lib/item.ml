type item_type =
  | Food
  | Entertainment
  | Tool
  | Other

type item = {
  typeOfItem : item_type;
  name : string;
  price : int;
  food_stat : int;
  happiness_stat : int;
  hygiene_stat : int;
}

let item_type_from_string = function
  | "food" -> Food
  | "entertainment" -> Entertainment
  | "tool" -> Tool
  | _ -> Other

let string_from_item_type = function
  | Food -> "a food item"
  | Entertainment -> "an entertainment item"
  | Tool -> "a tool item"
  | Other -> ""

let init lst =
  let property = List.nth lst in
  {
    typeOfItem = item_type_from_string (property 0);
    name = property 1;
    price = int_of_string (property 2);
    food_stat = int_of_string (property 3);
    happiness_stat = int_of_string (property 4);
    hygiene_stat = int_of_string (property 5);
  }

let name item = item.name
let price item = item.price

let displayDetails item =
  "\n" ^ item.name ^ " is "
  ^ string_from_item_type item.typeOfItem
  ^ " that increases a pet's hunger by "
  ^ string_of_int item.food_stat
  ^ ", happiness by "
  ^ string_of_int item.happiness_stat
  ^ ", and hygiene by "
  ^ string_of_int item.hygiene_stat
