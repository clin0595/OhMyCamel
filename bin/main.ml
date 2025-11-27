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
  let background_texture = load_texture "assets/Home_Page.png" in

  let message = ref "" in
  let pet_message = ref "" in
  ShopState.load ();
  NumberGameState.load ();

  while not (window_should_close ()) do
    begin_drawing ();
    clear_background Color.raywhite;

    draw_texture background_texture 0 0 Color.white;

    (match get_state () with
    (* Home logic goes here *)
    | Home ->
        (* draw_text "HOME PAGE" 300 100 40 Color.black; *)
        draw_text "Press P to take care of your pet" 345 590 35 Color.black;
        (* draw_text "Press N to play the Number Game" 220 200 20
           Color.darkgray; draw_text "Press C to play the Clicking Game" 220 240
           20 Color.darkgray; draw_text "Press S to open the Shop" 220 280 20
           Color.darkgray; *)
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
        draw_text
          ("Actions Remaining: " ^ string_of_int !actions_remaining)
          10 10 20 Color.black;
        draw_text ("Day: " ^ string_of_int !day) 20 40 20 Color.darkgray;
        draw_text
          ("Pet Name: " ^ Pet_state.MyCamel.get_name !pet)
          300 80 30 Color.black;
        draw_text
          ("Hunger: " ^ string_of_int (Pet_state.MyCamel.get_food !pet))
          300 160 20 Color.darkgreen;
        draw_text
          ("Happiness: " ^ string_of_int (Pet_state.MyCamel.get_happy !pet))
          300 120 20 Color.darkblue;
        draw_text
          ("Hygiene: " ^ string_of_int (Pet_state.MyCamel.get_clean !pet))
          300 200 20 Color.darkpurple;
        draw_text
          ("Coins: " ^ string_of_int (Inventory.getBalance ()))
          300 240 20 Color.gold;
        draw_text !pet_message 200 400 20 Color.darkgray;
        draw_text "Actions:" 50 100 25 Color.black;
        draw_text "Press 1 to Play (+10 Happiness)" 50 140 20 Color.darkgray;
        draw_text "Press 2 to Feed (+10 Hunger)" 50 180 20 Color.darkgray;
        draw_text "Press 3 to Clean (+10 Hygiene)" 50 220 20 Color.darkgray;
        draw_text "Press N to play Number Game (earn coins)" 50 260 20
          Color.darkgray;
        draw_text "Press C to play Clicking Game (earn coins)" 50 300 20
          Color.darkgray;
        draw_text "Press S to open the Shop (earn coins)" 50 340 20
          Color.darkgray;
        draw_text "Press E to End Turn" 50 380 20 Color.red;
        draw_text "Press H to go Home" 50 420 20 Color.brown;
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
  unload_texture background_texture;

  close_window ()
