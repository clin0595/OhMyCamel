open Raylib
open Game_Logic

let () =
  init_window 800 450 "Number Game";
  set_target_fps 60;

  let state = ref GameState.Home in
  let number_game_info = ref (NumberGame.initial_game_info ()) in
  let message = ref "" in

  while not (window_should_close ()) do
    begin_drawing ();
    clear_background Color.raywhite;

    (match !state with
    (* Home logic goes here *)
    | GameState.Home ->
        draw_text "HOME PAGE" 300 100 40 Color.black;
        draw_text "Press N to play the Number Game" 200 200 20 Color.darkgray;
        draw_text "Press S to open the Shop" 250 240 20 Color.darkgray;

        if is_key_pressed Key.N then (
          state := GameState.NumberGame;
          number_game_info := NumberGame.initial_game_info ();
          message := "");

        if is_key_pressed Key.S then state := GameState.Shop
    (* Number game logic goes here *)
    | GameState.NumberGame ->
        draw_text "NUMBER GAME" 270 50 30 Color.darkgreen;
        draw_text
          "Professor Clarkson is thinking of a number \n\
          \ from 0 to 9. What is he thinking of?"
          260 120 20 Color.black;
        draw_text !message 200 200 20 Color.darkgray;
        draw_text "Press H to go home" 270 400 20 Color.darkgray;

        let stop_game = ref false in
        let key = get_key_pressed () in

        (if key >= Key.Zero && key <= Key.Nine then
           let guess = Key.to_int key - Key.to_int Key.Zero in
           let result = NumberGame.guess_logic !number_game_info guess in
           match result with
           | NumberGame.Correct coins ->
               message :=
                 Printf.sprintf
                   "That's correct! Professor Clarkson is impressed. \n\
                   \ He gives you %d coins. \n\
                   \ You now have (insert coins here) coins!"
                   coins
           | NumberGame.Incorrect tries ->
               message := Printf.sprintf "Incorrect! %d tries remaining." tries
           | NumberGame.Game_over n ->
               stop_game := true;
               message :=
                 Printf.sprintf
                   "💀 Game over! The number was %d.  \n\
                    Professor Clarkson tells you to try again next time. \n\
                   \ Press H to go home."
                   n);

        (* If game over, press any key to go home *)
        if !stop_game && get_key_pressed () <> Key.Null then (
          state := GameState.Home;
          number_game_info := NumberGame.initial_game_info ();
          message := "");

        if is_key_pressed Key.H then (
          state := GameState.Home;
          number_game_info := NumberGame.initial_game_info ();
          message := "")
    (* Put Shop graphics here *)
    | GameState.Shop ->
        draw_text "SHOP PAGE" 320 150 30 Color.darkblue;
        draw_text "Press H to go home" 270 400 20 Color.darkgray;

        if is_key_pressed Key.H then (
          state := GameState.Home;
          message := ""));

    end_drawing ()
  done;

  close_window ()
