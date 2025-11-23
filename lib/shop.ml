exception ItemNotInShop

(**[shopInventory] is an Array of all items currently in shop*)
let shop_inventory = ref [||]

let initShop =
  let itemlst = Csv.load "data/storeItems.csv" in
  shop_inventory :=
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
      !shop_inventory
    |> Array.fold_left ( ^ ) ""
  in
  header ^ body

let get_shop_inventory = !shop_inventory
let get_item_details item = Item.displayDetails item
let purchase_item item = Inventory.buy item
