open Raylib
open Game_logic
open Inventory
open Pet_state.MyCamel

let selected_index = ref 0
let inventory_message = ref ""

let draw_inventory () =
  draw_rectangle 50 50 1200 700 Color.white;
  draw_rectangle 60 60 1180 80 Color.brown;
  draw_text "Inventory" 500 80 40 Color.black;
  draw_text "Press P to return to Pet" 450 680 20 Color.black;
  draw_text "Use arrow keys to navigate, Enter to use item" 350 720 20
    Color.black

let draw_inventory_items () =
  let items = Inventory.get_inventory () in
  if List.length items = 0 then
    draw_text "Your inventory is empty! Visit shop to buy items." 300 350 25
      Color.black
  else (
    draw_text
      ("Total items: " ^ string_of_int (List.length items))
      80 160 20 Color.black;
    List.iteri
      (fun i item ->
        let y_pos = 200 + (i * 80) in
        let color = i = !selected_index in
        if color then draw_rectangle 70 (y_pos - 5) 1160 70 Color.gold;
        draw_rectangle 80 y_pos 1140 60
          (if color then Color.lightgray else Color.white);
        draw_text (Item.name item) 100 (y_pos + 10) 25 Color.black;
        let stats = Item.displayDetails item in
        draw_text
          (Printf.sprintf "Type: %s" (List.nth stats 1))
          400 (y_pos + 10) 20 Color.darkgray;
        draw_text
          (Printf.sprintf "Food: +%s" (List.nth stats 2))
          650 (y_pos + 10) 20 Color.darkgreen;
        draw_text
          (Printf.sprintf "Happiness: +%s" (List.nth stats 3))
          800 (y_pos + 10) 20 Color.darkblue;
        draw_text
          (Printf.sprintf "Energy: +%s" (List.nth stats 4))
          950 (y_pos + 10) 20 Color.darkpurple;
        if color then
          draw_text "< Press ENTER to use >" 1050 (y_pos + 15) 18 Color.red)
      items;
    if !inventory_message <> "" then
      draw_text !inventory_message 100 650 22 Color.darkgray)

(** [handle_inventory_input pet_ref actions_ref message_ref] handles keyboard
    input for inventory *)
let handle_inventory_input pet_ref actions_ref pet_message_ref =
  let items = Inventory.get_inventory () in
  let max_index = max 0 (List.length items - 1) in

  (* Navigate inventory *)
  if is_key_pressed Key.Down then (
    selected_index := min max_index (!selected_index + 1);
    inventory_message := "");

  if is_key_pressed Key.Up then (
    selected_index := max 0 (!selected_index - 1);
    inventory_message := "");

  (* Use item *)
  (if is_key_pressed Key.Enter && List.length items > 0 && !actions_ref > 0 then
     try
       let item = Inventory.use_item !selected_index in
       pet_ref := Pet_state.MyCamel.use_item !pet_ref item;
       actions_ref := !actions_ref - 1;

       let stats = Item.displayDetails item in
       inventory_message :=
         Printf.sprintf "Used %s! Food: +%s, Happiness: +%s, Clean: +%s"
           (Item.name item) (List.nth stats 2) (List.nth stats 3)
           (List.nth stats 4);
       pet_message_ref := !inventory_message;

       (* Adjust selected index if needed *)
       let new_length = List.length (Inventory.get_inventory ()) in
       if !selected_index >= new_length && new_length > 0 then
         selected_index := new_length - 1
       else if new_length = 0 then selected_index := 0
     with Inventory.EmptyInventory -> inventory_message := "No item selected!");

  if is_key_pressed Key.Enter && !actions_ref = 0 then
    inventory_message := "No actions remaining today!";

  (* Return to pet care *)
  if is_key_pressed Key.P then (
    GameState.set_state PetCare;
    inventory_message := "";
    selected_index := 0)

let run_inventory pet_ref actions_ref pet_message_ref =
  draw_inventory ();
  draw_inventory_items ();
  handle_inventory_input pet_ref actions_ref pet_message_ref
