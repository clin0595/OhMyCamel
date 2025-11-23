exception ItemNotInShop

val initShop : unit
(**[initShop] initializes the shop where the items are defined in
   [data/storeItems.csv]*)

val shop_to_string : string
(**[shop_to_string] is the string representation of the shop, containing all
   items name and price*)

val get_shop_inventory : Item.item array
(**[get_shop_inventory] is the shop's inventory*)

val get_item_details : Item.item -> string list
(**[get_item_details i] returns the details of the item at index i*)

val purchase_item : Item.item -> unit
(**[purchase_item i] purchases the item at index i*)
