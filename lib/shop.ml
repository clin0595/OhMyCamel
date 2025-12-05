(**[shopInventory] is an Array of all items currently in shop*)
let shop_inventory = ref [||]

let init_shop file_path =
  let itemlst = Csv.load file_path in
  shop_inventory :=
    Array.init (List.length itemlst) (fun i -> Item.init (List.nth itemlst i))

let get_shop_inventory () = !shop_inventory
let get_item_details item = Item.displayDetails item
let purchase_item item = Inventory.buy item
