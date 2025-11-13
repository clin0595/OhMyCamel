open Raylib
open Game_Logic

let state = ref GameState.Home

let rec shop_command () =
  let user_input = read_line () in
  if String.lowercase_ascii user_input = "close shop" then (
    print_endline "shop closed";
    state := Home)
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
      | "buy" -> print_endline "buying isn't avaliable yet"
      | _ -> print_endline "invalid command"
    else print_endline "invalid command";
    shop_command ()

let openShop () =
  Shop.initShop;
  print_endline "Welcome to the Shop";
  print_endline Shop.shop_to_string;
  print_endline
    "avaliable commands: (* input item number in place of i)\n\
    \    - [details i] - see details of item i\n\
    \    - [buy i]: purchase item i\n\
    \    - [close shop]: close shop page";
  shop_command ()

let () =
  init_window 800 450 "My Game";
  set_target_fps 60;

  while not (window_should_close ()) do
    begin_drawing ();
    clear_background Color.raywhite;

    (match !state with
    | GameState.Home ->
        draw_text "HOME PAGE" 320 150 30 Color.white;
        draw_text "Press N to play the Number Game" 220 250 20 Color.darkgray;
        draw_text "Press S to open the Shop" 250 280 20 Color.darkgray;
        if is_key_pressed Key.N then state := GameState.NumberGame;
        if is_key_pressed Key.S then state := GameState.Shop
    | GameState.NumberGame ->
        draw_text "NUMBER GAME PAGE" 270 200 25 Color.darkgreen;
        draw_text "Press H to go home" 280 260 20 Color.darkgray;
        if is_key_pressed Key.H then state := GameState.Home
          (* call functions from NumberGame module here *)
    | GameState.Shop ->
        draw_text "SHOP PAGE" 320 200 25 Color.darkblue;
        draw_text "Press H to go home" 280 260 20 Color.darkgray;
        end_drawing ();
        openShop ();
        if is_key_pressed Key.H then state := GameState.Home);

    end_drawing ()
  done;

  close_window ()
