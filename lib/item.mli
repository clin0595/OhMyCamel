type item

(**[item_type] is the type of an item. An item can be of type [Food],
   [Entertainment], [Tool], or [Other]*)
type item_type =
  | Food
  | Entertainment
  | Tool
  | Other

val init : string list -> item
(**[init lst] creates a new item from [lst]*)

val name : item -> string
(**[name item] is the name of [item]*)

val price : item -> int
(**[price item] is the price of [item]*)

val image : item -> string
(**[image item] is the string file path of the item's image*)

val food_stat : item -> int
(**[food_stat item] is the food stat of [item]*)

val happiness_stat : item -> int
(**[happiness_stat item] is the happiness stat of [item]*)

val hygiene_stat : item -> int
(**[hygiene_stat item] is the hygiene stat of [item]*)

val displayDetails : item -> string list
(**[displayDetails item] is list of string description of [item], with its name,
   stats, and type of item*)
