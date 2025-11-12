open Raylib
open Game_Logic

let () =
  init_window 800 450 "My Game";
  set_target_fps 60;

  let state = ref GameState.Home in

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
        if is_key_pressed Key.H then state := GameState.Home);

    end_drawing ()
  done;

  close_window ()
