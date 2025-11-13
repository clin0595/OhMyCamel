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

val displayDetails : item -> string
(**[displayDetails item] is string description of [item], displaying its name,
   stats, and type of item*)
