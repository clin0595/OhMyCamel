exception ItemNotInShop

(**[shopInventory] is an Array of all items currently in shop*)
let shopInventory = ref [||]

let initShop =
  let itemlst = Csv.load "data/storeItems.csv" in
  shopInventory :=
    Array.init (List.length itemlst) (fun i -> Item.init (List.nth itemlst i))

let shop_to_string =
  let header =
    Printf.sprintf "       %-3s %-15s %7s\n       %-3s %-15s %7s\n" "No." "Item"
      "Price" "---" "---------------" "-----"
  in
  let body =
    Array.mapi
      (fun i item ->
        Printf.sprintf "       %3d  %-15s %6d\n" i (Item.name item)
          (Item.price item))
      !shopInventory
    |> Array.fold_left ( ^ ) ""
  in
  header ^ body

let interact_with_item i action =
  if Array.length !shopInventory - 1 < i then raise ItemNotInShop else action

let get_item_details i =
  interact_with_item i Item.displayDetails !shopInventory.(i)

let purchase_item i = interact_with_item i Inventory.buy !shopInventory.(i)
