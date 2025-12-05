open Raylib
open Game_logic

(**[draw_stats pet day actions_remaining] draws the text detailing the current
   stats of the pet onto view*)
let draw_stats pet day actions_remaining =
  draw_text
    ("Actions Remaining: " ^ string_of_int !actions_remaining)
    980 85 20 Color.black;
  draw_text ("Day: " ^ string_of_int !day) 980 45 30 Color.black;
  draw_text
    ("Pet Name: " ^ Pet_state.MyCamel.get_name !pet)
    60 45 30 Color.black;
  draw_text
    ("Happiness: " ^ string_of_int (Pet_state.MyCamel.get_happy !pet))
    60 90 20 Color.darkblue;
  draw_text
    ("Hygiene: " ^ string_of_int (Pet_state.MyCamel.get_clean !pet))
    60 170 20 Color.darkpurple;
  draw_text
    ("Hunger: " ^ string_of_int (Pet_state.MyCamel.get_food !pet))
    60 130 20 Color.darkgreen

(**[draw_actions] draws avaliable actions onto view*)
let draw_actions () =
  draw_text "Actions:" 60 390 20 Color.brown;
  draw_text "Press:" 240 390 20 Color.brown;
  draw_text "Inventory" 60 420 20 Color.darkgray;
  draw_text "I" 280 420 20 Color.brown;
  draw_text "Matching Game" 60 455 20 Color.darkgray;
  draw_text "M" 280 455 20 Color.brown;
  draw_text "Jumping Camel" 60 495 20 Color.darkgray;
  draw_text "J" 280 495 20 Color.brown;
  draw_text "Number Game" 60 538 20 Color.darkgray;
  draw_text "N" 280 538 20 Color.brown;
  draw_text "Dune!" 60 580 20 Color.darkgray;
  draw_text "D" 280 580 20 Color.brown

let pet_game_run pet day actions_remaining pet_message =
  draw_stats pet day actions_remaining;
  draw_text
    ("Coins: " ^ string_of_int (Inventory.getBalance ()))
    250 170 20 Color.gold;
  draw_text "Open Shop" 250 90 20 Color.darkgray;
  draw_text "S" 370 90 20 Color.brown;
  draw_text "End Turn" 250 130 20 Color.red;
  draw_text "E" 370 130 20 Color.red;

  draw_text !pet_message 400 755 25 Color.black;

  draw_text "Care for your pet using" 60 280 20 Color.brown;
  draw_text "items from inventory!" 60 300 20 Color.brown;
  draw_text "Play mini-games to earn" 60 340 20 Color.brown;
  draw_text "coins!" 60 360 20 Color.brown;
  draw_actions ()

let state_of_game action pet_message message =
  if is_key_pressed Key.N then (
    action Pet_state.MyCamel.PlayNumber;
    message := "");
  if is_key_pressed Key.S then GameState.set_state Shop;
  if is_key_pressed Key.I then GameState.set_state Inventory;
  if is_key_pressed Key.D then action Pet_state.MyCamel.PlayTarget;
  if is_key_pressed Key.J then action Pet_state.MyCamel.PlayCamel;
  if is_key_pressed Key.M then action Pet_state.MyCamel.PlayMatching;
  if is_key_pressed Key.H then (
    GameState.set_state Home;
    message := "");
  if is_key_pressed Key.E then (
    action Pet_state.MyCamel.EndTurn;
    message := "";
    pet_message := "")
