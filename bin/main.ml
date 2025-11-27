open Raylib
open Game_logic
open GameState
open States

let pet = ref (Pet_state.MyCamel.create "Camel")
let actions_remaining = ref 2
let day = ref 1

let end_turn () =
  pet := Pet_state.MyCamel.decrease_stat !pet;
  actions_remaining := 2;
  day := !day + 1;
  if not (Pet_state.MyCamel.is_alive !pet) then set_state GameOver

let action action =
  if !actions_remaining > 0 then (
    actions_remaining := !actions_remaining - 1;
    match action with
    | Pet_state.MyCamel.Play -> pet := Pet_state.MyCamel.play !pet 10
    | Pet_state.MyCamel.Feed -> pet := Pet_state.MyCamel.feed !pet 15
    | Pet_state.MyCamel.Clean -> pet := Pet_state.MyCamel.clean !pet 20
    | Pet_state.MyCamel.PlayNumberGame -> set_state NumberGame
    | Pet_state.MyCamel.EndTurn ->
        actions_remaining := 0;
        end_turn ());
  if
    !actions_remaining = 0
    && action <> Pet_state.MyCamel.EndTurn
    && action <> Pet_state.MyCamel.PlayNumberGame
  then end_turn ()

let () =
  init_window 1300 800 "Camel Pet Simulator";
  set_target_fps 60;
  let home_texture = load_texture "assets/Home_Page.png" in
  let pet_sim_texture = load_texture "assets/pet_sim.png" in

  let message = ref "" in
  let pet_message = ref "" in
  ShopState.load ();
  NumberGameState.load ();

  while not (window_should_close ()) do
    begin_drawing ();
    clear_background Color.raywhite;

    (match get_state () with
    (* Home logic goes here *)
    | Home ->
        draw_texture home_texture 0 0 Color.white;
        (* draw_text "HOME PAGE" 300 100 40 Color.black; *)
        draw_text "Press P to take care of your pet" 345 590 35 Color.black;

        if is_key_pressed Key.P then (
          set_state PetCare;
          pet_message := "");
        if is_key_pressed Key.N then (
          set_state NumberGame;
          message := "");
        if is_key_pressed Key.S then set_state Shop;
        if is_key_pressed Key.C then set_state ClickingGame;
        if is_key_pressed Key.J then set_state CamelGame
    (* Number game logic goes here *)
    | NumberGame -> NumberGameState.number_game_run message
    | CamelGame -> CamelGameState.camel_game_run ()
    (* Put Shop graphics here *)
    | Shop -> ShopState.run_shop ()
    | ClickingGame -> ClickingGameState.run_game ()
    | PetCare ->
        draw_texture pet_sim_texture 0 0 Color.white;

        draw_text
          ("Actions Remaining: " ^ string_of_int !actions_remaining)
          980 85 20 Color.black;
        draw_text ("Day: " ^ string_of_int !day) 980 45 30 Color.black;
        draw_text
          ("Pet Name: " ^ Pet_state.MyCamel.get_name !pet)
          60 45 30 Color.black;
        draw_text
          ("Hunger: " ^ string_of_int (Pet_state.MyCamel.get_food !pet))
          60 90 20 Color.darkgreen;
        draw_text
          ("Happiness: " ^ string_of_int (Pet_state.MyCamel.get_happy !pet))
          60 130 20 Color.darkblue;
        draw_text
          ("Hygiene: " ^ string_of_int (Pet_state.MyCamel.get_clean !pet))
          60 170 20 Color.darkpurple;
        draw_text
          ("Coins: " ^ string_of_int (Inventory.getBalance ()))
          280 170 20 Color.gold;
        draw_text "Open Shop" 280 90 20 Color.darkgray;
        draw_text "S" 400 90 20 Color.darkbrown;
        draw_text "End Turn" 280 130 20 Color.red;
        draw_text "E" 400 130 20 Color.red;

        draw_text !pet_message 200 400 20 Color.darkgray;
        draw_text "Actions:" 60 280 25 Color.black;
        draw_text "Press:" 240 280 20 Color.darkbrown;
        draw_text "Play (+10 Happiness)" 60 320 20 Color.darkgray;
        draw_text "1" 280 320 20 Color.darkbrown;
        draw_text "Feed (+10 Hunger)" 60 360 20 Color.darkgray;
        draw_text "2" 280 360 20 Color.darkbrown;
        draw_text "Clean (+10 Hygiene)" 60 400 20 Color.darkgray;
        draw_text "3" 280 400 20 Color.darkbrown;
        draw_text "Earn coins" 60 440 20 Color.darkgray;
        draw_text "Number Game" 60 480 20 Color.darkgray;
        draw_text "N" 280 480 20 Color.darkbrown;
        draw_text "Clicking Game" 60 520 20 Color.darkgray;
        draw_text "C" 280 520 20 Color.darkbrown;

        if is_key_pressed Key.One then (
          action Pet_state.MyCamel.Play;
          pet_message := "You played with your pet! +10 Happiness");
        if is_key_pressed Key.Two then (
          action Pet_state.MyCamel.Feed;
          pet_message := "You fed your pet! +10 Hunger");
        if is_key_pressed Key.Three then (
          action Pet_state.MyCamel.Clean;
          pet_message := "You cleaned your pet! +10 Hygiene");
        if is_key_pressed Key.N then (
          set_state NumberGame;

          message := "");
        if is_key_pressed Key.E then (
          action Pet_state.MyCamel.EndTurn;
          message := "");
        if is_key_pressed Key.H then (
          set_state Home;
          message := "")
    | GameOver ->
        draw_text "GAME OVER" 300 150 40 Color.red;
        draw_text "Your pet has died!." 250 200 20 Color.darkgray;
        draw_text
          ("Survived Days: " ^ string_of_int !day)
          300 240 20 Color.darkgray;
        draw_text "Press R to Restart" 280 280 20 Color.darkgray;
        if is_key_pressed Key.R then (
          pet := Pet_state.MyCamel.create "Camel";
          actions_remaining := 2;
          day := 1;
          set_state Home));
    end_drawing ()
  done;
  unload_texture home_texture;
  unload_texture pet_sim_texture;

  close_window ()
