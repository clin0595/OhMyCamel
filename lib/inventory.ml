open Item

exception TooPoor

(**[balance] is the total amount of currency the player currently has*)
let balance = ref 0

(**[inventory] is a list of all purchased items*)
let inventory = ref []

(**[store_in_inventory item] stores item inside [inventory]*)
let store_in_inventory item = inventory := item :: !inventory

let buy item =
  if !balance >= Item.price item then (
    balance := !balance - Item.price item;
    store_in_inventory item)
  else raise TooPoor

let earn amount = balance := !balance + amount
let getBalance () = !balance
