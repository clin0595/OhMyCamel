open Raylib
open Game_logic

type state =
  | Menu
  | Details

let current_state = ref Menu
let item_images = ref [||]
let shop_card = Rectangle.create 335. 195. 630. 410.
let item_boxes = Array.make 9 (Rectangle.create 0. 0. 0. 0.)
let current_click_x = ref 0
let current_click_y = ref 0

let load () =
  item_images :=
    Array.map
      (fun item ->
        let item_image = load_image (Item.image item) in
        let item_image_tex = load_texture_from_image item_image in
        unload_image item_image;
        item_image_tex)
      Shop.get_shop_inventory

(* let rec shop_command () = let user_input = read_line () in if
   String.lowercase_ascii user_input = "close shop" then ( print_endline "shop\n
   closed"; GameState.set_state GameState.Home) else let parse_input = Str.split
   (Str.regexp " ") (String.lowercase_ascii user_input) in if List.length
   parse_input = 2 then match List.hd parse_input with | "details" -> ( let
   index = int_of_string (List.nth parse_input 1) in try print_endline
   (Shop.get_item_details index) with Shop.ItemNotInShop -> print_endline
   "invalid item") | "buy" -> ( let index = int_of_string (List.nth parse_input
   1) in try let () = Shop.purchase_item index in print_endline ("Purchase\n
   successful. Your remaining balance is " ^ string_of_int (Inventory.getBalance
   ()) ^ ".") with Inventory.TooPoor -> print_endline "You do not have enough\n
   funds to make this purchase.") | _ -> print_endline "invalid command" else
   print_endline "invalid command"; shop_command ()

   let open_shop () = Shop.initShop; print_endline "Welcome to the Shop";
   print_endline Shop.shop_to_string; print_endline "avaliable commands: (*\n\ \
   input item number in place of i)\n\ \ - [details i] - see details of item\n\
   \ i\n\ \ - [buy i]: purchase item i\n\ \ - [close shop]: close shop page";
   shop_command () *)

let draw_shop_card item =
  draw_rectangle_rec shop_card Color.beige;
  draw_rectangle 405 520 225 50 Color.red;
  Raylib.draw_text "Back" 415 533 24 Color.white;
  draw_rectangle 670 520 225 50 Color.green;
  Raylib.draw_text
    ("Purchase: $" ^ string_of_int (Item.price item))
    680 533 24 Color.white;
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

let get_index x y =
  if x < 405 || x > 915 || y < 155 || y > 665 then 0
  else
    let col = (x - 405) / 170 in
    let row = (y - 155) / 170 in
    (row * 3) + col

let item_click () =
  if is_mouse_button_pressed MouseButton.Left then (
    current_click_x := get_mouse_x ();
    current_click_y := get_mouse_y ();
    match !current_state with
    | Menu ->
        if
          check_collision_point_rec
            (Raylib.get_mouse_position ())
            item_boxes.(get_index !current_click_x !current_click_y)
        then current_state := Details
    | Details -> current_state := Menu)

let draw_items () =
  Array.iteri
    (fun i tex ->
      draw_texture tex (405 + (i mod 3 * 170)) (155 + (i / 3 * 170)) Color.white;
      Array.set item_boxes i
        (Rectangle.create
           (405. +. (float_of_int (i mod 3) *. 170.))
           (155. +. (float_of_int (i / 3) *. 170.))
           125. 125.))
    !item_images

let shop_state () =
  if !current_state = Menu then draw_items ()
  else
    draw_shop_card
      Shop.get_shop_inventory.(get_index !current_click_x !current_click_y);
  item_click ();
  if is_key_pressed Key.H then GameState.set_state Home

(* end_drawing (); open_shop (); *)
