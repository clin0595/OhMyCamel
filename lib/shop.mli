val init_shop : string -> unit
(**[init_shop file_path] initializes the shop where the items are defined in
   [file_path]*)

val get_shop_inventory : unit -> Item.item array
(**[get_shop_inventory] is the shop's inventory*)

val get_item_details : Item.item -> string list
(**[get_item_details i] returns the details of the item at index i*)

val purchase_item : Item.item -> unit
(**[purchase_item i] purchases the item at index i*)
