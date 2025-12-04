exception TooPoor
exception EmptyInventory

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
let get_inventory () = !inventory

(**[use_item index] removes and returns the item at [index] from the inventory
   list*)
let use_item index =
  if List.length !inventory = 0 then raise EmptyInventory
  else
    let item = List.nth !inventory index in
    inventory := List.filteri (fun i _ -> i <> index) !inventory;
    item

let reset_balance () = balance := 0
