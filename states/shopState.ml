open Raylib
open Game_logic

let rec shop_command () =
  let user_input = read_line () in
  if String.lowercase_ascii user_input = "close shop" then (
    print_endline "shop closed";
    GameState.set_state GameState.Home)
  else
    let parse_input =
      Str.split (Str.regexp " ") (String.lowercase_ascii user_input)
    in
    if List.length parse_input = 2 then
      match List.hd parse_input with
      | "details" -> (
          let index = int_of_string (List.nth parse_input 1) in
          try print_endline (Shop.get_item_details index)
          with Shop.ItemNotInShop -> print_endline "invalid item")
      | "buy" -> (
          let index = int_of_string (List.nth parse_input 1) in
          try
            let () = Shop.purchase_item index in
            print_endline
              ("Purchase successful. Your remaining balance is "
              ^ string_of_int (Inventory.getBalance ())
              ^ ".")
          with Inventory.TooPoor ->
            print_endline "You do not have enough funds to make this purchase.")
      | _ -> print_endline "invalid command"
    else print_endline "invalid command";
    shop_command ()

let open_shop () =
  Shop.initShop;
  print_endline "Welcome to the Shop";
  print_endline Shop.shop_to_string;
  print_endline
    "avaliable commands: (* input item number in place of i)\n\
    \    - [details i] - see details of item i\n\
    \    - [buy i]: purchase item i\n\
    \    - [close shop]: close shop page";
  shop_command ()

let item_click () =
  if is_mouse_button_pressed MouseButton.Left then
    let x = get_mouse_x () in
    let y = get_mouse_y () in
    print_endline (string_of_int x ^ ", " ^ string_of_int y)

let draw_shop_items () =
  let item_Image = load_image "assets/Temp_Image.png" in
  let item_Image_tex = load_texture_from_image item_Image in
  draw_texture item_Image_tex 100 100 Color.white;
  unload_image item_Image

let shop_state () =
  draw_text "SHOP PAGE" 320 150 30 Color.darkblue;
  draw_text "Press H to go home" 270 400 20 Color.darkgray;
  draw_shop_items ();
  end_drawing ();
  open_shop ();
  item_click ()
