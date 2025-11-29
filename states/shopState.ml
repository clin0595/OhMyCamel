open Raylib
open Game_logic

(**[state] is the state of the shop. [Menu] is the shop front page and [Details]
   is the shop cards.*)
type state =
  | Menu
  | Details

(**[current_state] is current state of the shop.*)
let current_state = ref Menu

(** [bg_texture] stores the background texture *)
let bg_texture = ref None

(**[item_images] is an array of the textures of the imported item images*)
let item_images = ref [||]

(**[item_boxes] is an array of rectange of the item images, allowing for
   computing collisions*)
let item_boxes = Array.make 9 (Rectangle.create 0. 0. 0. 0.)

(**[buy_button] is the rectange of the buy button, allowing for computing
   collisions*)
let buy_button = Rectangle.create 670. 520. 225. 50.

(**[back_button] is the rectange of the back button, allowing for computing
   collisions*)
let back_button = Rectangle.create 405. 520. 225. 50.

(**[current_click_x] is the current x coordinate of most recent item click*)
let current_click_x = ref 0

(**[current_click_y] is the current y coordinate of most recent item click*)
let current_click_y = ref 0

let load () =
  let bg_img = load_image "assets/store_bg.png" in
  bg_texture := Some (load_texture_from_image bg_img);
  unload_image bg_img;

  item_images :=
    Array.map
      (fun item ->
        let item_image = load_image (Item.image item) in
        let item_image_tex = load_texture_from_image item_image in
        unload_image item_image;
        item_image_tex)
      Shop.get_shop_inventory

(**[draw_shop_card item] draws the item cards onto view*)
let draw_shop_card item =
  draw_rectangle 335 195 630 410 Color.pink;
  draw_rectangle_rec back_button Color.red;
  Raylib.draw_text "Back" 415 533 24 Color.white;
  draw_rectangle_rec buy_button Color.green;
  Raylib.draw_text
    ("Purchase: $" ^ string_of_int (Item.price item))
    680 533 24
    (if Item.price item > Inventory.getBalance () then Color.red
     else Color.white);
  let description = Shop.get_item_details item in
  Raylib.draw_text
    (List.nth description 0 ^ " is " ^ List.nth description 1 ^ ".")
    380 250 30 Color.black;
  Raylib.draw_text "Stats: " 400 300 25 Color.black;
  Raylib.draw_text ("Food: +" ^ List.nth description 2) 420 330 25 Color.black;
  Raylib.draw_text
    ("Happiness: +" ^ List.nth description 3)
    420 360 25 Color.black;
  Raylib.draw_text
    ("Hygiene: +" ^ List.nth description 4)
    420 390 25 Color.black

(**[draw_balance] draws balance onto view*)
let draw_balance () =
  draw_text ("$" ^ string_of_int (Inventory.getBalance ())) 60 65 30 Color.black

(**[draw_items] draws the item textures onto view*)
let draw_items () =
  Array.iteri
    (fun i tex ->
      draw_texture tex (405 + (i mod 3 * 170)) (240 + (i / 3 * 170)) Color.white;
      Array.set item_boxes i
        (Rectangle.create
           (405. +. (float_of_int (i mod 3) *. 170.))
           (240. +. (float_of_int (i / 3) *. 170.))
           150. 300.))
    !item_images

(**[get_index x y] returns the corresponding item index in the shop inventory
   from the mouse click coordinates*)
let get_index x y =
  if x < 405 || x > 915 || y < 155 || y > 665 then 0
  else
    let col = (x - 405) / 170 in
    let row = (y - 155) / 170 in
    (row * 3) + col

(**[process_click] processes each mouse click. If the [current_state] is [Menu]
   it computes the corresponding index of the item being clicked and draws the
   item's card onto view. If the [current_state] is [Details] it checks if the
   back or buy button is pressed. If back button is pressed, the state is
   returned to menu. If buy is pressed, it processes the purchase of the item.*)
let process_click () =
  if is_mouse_button_pressed MouseButton.Left then (
    if !current_state = Menu then (
      current_click_x := get_mouse_x ();
      current_click_y := get_mouse_y ());
    match !current_state with
    | Menu ->
        if
          check_collision_point_rec
            (Raylib.get_mouse_position ())
            item_boxes.(get_index !current_click_x !current_click_y)
        then current_state := Details
    | Details -> (
        if check_collision_point_rec (Raylib.get_mouse_position ()) back_button
        then current_state := Menu;
        if check_collision_point_rec (Raylib.get_mouse_position ()) buy_button
        then
          try
            Shop.purchase_item
              Shop.get_shop_inventory.(get_index !current_click_x
                                         !current_click_y);
            current_state := Menu
          with Inventory.TooPoor -> print_endline "no money"))

let run_shop () =
  (match !bg_texture with
  | Some tex -> draw_texture tex 0 0 Color.white
  | None -> ());
  draw_balance ();
  draw_items ();
  if !current_state <> Menu then
    draw_shop_card
      Shop.get_shop_inventory.(get_index !current_click_x !current_click_y);
  process_click ();
  if is_key_pressed Key.P then GameState.set_state PetCare
