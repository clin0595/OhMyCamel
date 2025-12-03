open Raylib
open Game_logic

let pet_game_run pet day actions_remaining pet_message =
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
    60 130 20 Color.darkgreen;
  draw_text
    ("Coins: " ^ string_of_int (Inventory.getBalance ()))
    250 170 20 Color.gold;
  draw_text "Open Shop" 250 90 20 Color.darkgray;
  draw_text "S" 370 90 20 Color.brown;
  draw_text "Open Inventory" 250 130 20 Color.darkgray;
  draw_text "I" 420 130 20 Color.brown;
  draw_text "End Turn" 500 90 20 Color.red;
  draw_text "E" 620 90 20 Color.red;

  draw_text !pet_message 400 755 25 Color.black;

  draw_text "Actions:" 60 280 25 Color.black;
  draw_text "Press:" 240 280 20 Color.brown;
  draw_text "Play (+10 Happiness)" 60 320 20 Color.darkgray;
  draw_text "1" 280 320 20 Color.brown;
  draw_text "Feed (+10 Hunger)" 60 360 20 Color.darkgray;
  draw_text "2" 280 360 20 Color.brown;
  draw_text "Clean (+10 Hygiene)" 60 400 20 Color.darkgray;
  draw_text "3" 280 400 20 Color.brown;
  draw_text "Matching Game" 60 460 20 Color.darkgray;
  draw_text "M" 280 460 20 Color.brown;
  draw_text "Jumping Camel" 60 500 20 Color.darkgray;
  draw_text "J" 280 500 20 Color.brown;
  draw_text "Number Game" 60 540 20 Color.darkgray;
  draw_text "N" 280 540 20 Color.brown;
  draw_text "Dune!" 60 580 20 Color.darkgray;
  draw_text "D" 280 580 20 Color.brown

let stats_of_key action pet_message =
  if is_key_pressed Key.One then (
    action Pet_state.MyCamel.Play;
    pet_message := "You played with your pet! +10 Happiness");
  if is_key_pressed Key.Two then (
    action Pet_state.MyCamel.Feed;
    pet_message := "You fed your pet! +10 Hunger");
  if is_key_pressed Key.Three then (
    action Pet_state.MyCamel.Clean;
    pet_message := "You cleaned your pet! +10 Hygiene")

let state_of_game action pet_message message =
  stats_of_key action pet_message;

  if is_key_pressed Key.N then (
    GameState.set_state NumberGame;
    message := "");
  if is_key_pressed Key.S then GameState.set_state Shop;
  if is_key_pressed Key.I then GameState.set_state Inventory;
  if is_key_pressed Key.D then GameState.set_state TargetGame;
  if is_key_pressed Key.J then GameState.set_state CamelGame;
  if is_key_pressed Key.M then GameState.set_state MatchingGame;
  if is_key_pressed Key.H then (
    GameState.set_state Home;
    message := "");
  if is_key_pressed Key.E then (
    action Pet_state.MyCamel.EndTurn;
    message := "";
    pet_message := "")
