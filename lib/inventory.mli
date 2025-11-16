open Item

exception TooPoor

val earn : int -> unit
(**[earn amount] increases [balance] by [amount]*)

val buy : Item.item -> unit
(**[buy item] stores [item] in [inventory] and deducts the price of the item
   from balance. If there is insufficient amount of currency in balance, raise
   [TooPoor]*)

val getBalance : unit -> int
(**[getBalance] returns the current balance*)
