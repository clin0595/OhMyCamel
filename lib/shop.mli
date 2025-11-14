exception ItemNotInShop

val initShop : unit
(**[initShop] initializes the shop where the items are defined in
   [data/storeItems.csv]*)

val shop_to_string : string
(**[shop_to_string] is the string representation of the shop, containing all
   items name and price*)

val get_item_details : int -> string
(**[get_item_details i] returns the details of the item at index i*)

val purchase_item : int -> unit
