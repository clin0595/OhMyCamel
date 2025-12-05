exception TooPoor
exception EmptyInventory

val earn : int -> unit
(**[earn amount] increases [balance] by [amount]*)

val buy : Item.item -> unit
(**[buy item] stores [item] in [inventory] and deducts the price of the item
   from balance. If there is insufficient amount of currency in balance, raise
   [TooPoor]*)

val getBalance : unit -> int
(**[getBalance] returns the current balance*)

val get_inventory : unit -> Item.item list
(**[get_inventory] returns the current inventory list*)

val use_item : int -> Item.item
(**[use_item index] removes and returns the item at [index] from the inventory
   list. Raises [EmptyInventory] if the inventory is empty.*)

val reset_balance : unit -> unit
(**[reset_balance] sets user balance to 0. For testing purposes*)

val store_in_inventory : Item.item -> unit
(**[store_in_inventory item] adds [item] to the inventory. For testing purposes*)

val clear_inventory : unit -> unit
(**[clear_inventory] removes all items from inventory*)
