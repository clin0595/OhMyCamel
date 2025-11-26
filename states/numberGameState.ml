open Raylib
open Game_logic

(* Needed for the number game, please do not remove *)
let number_game_info = ref (NumberGame.initial_game_info ())
let game_over = ref false

let number_game_run message =
  (* Title + instructions *)
  draw_text "NUMBER GAME" 270 50 30 Color.darkgreen;
  draw_text
    "Professor Clarkson is thinking of a number \n\
     from 0 to 9. What is he thinking of?"
    260 120 20 Color.black;
  draw_text !message 200 200 20 Color.darkgray;

  (* Show home prompt only AFTER game ends *)
  if !game_over then draw_text "Press H to go home" 270 400 20 Color.darkgray;

  (* Gameplay logic *)
  (if not !game_over then
     let key = get_key_pressed () in

     if key >= Key.Zero && key <= Key.Nine then
       let guess = Key.to_int key - Key.to_int Key.Zero in
       let result = NumberGame.guess_logic !number_game_info guess in

       match result with
       | NumberGame.Correct coins ->
           message :=
             Printf.sprintf
               "That's correct! Professor Clarkson is impressed.\n\
                He gives you %d coins."
               coins;
           Inventory.earn coins;
           game_over := true
       | NumberGame.Incorrect tries ->
           message := Printf.sprintf "Incorrect! %d tries remaining." tries
       | NumberGame.Game_over n ->
           message :=
             Printf.sprintf "Game over! The number was %d.\nPress H to go home."
               n;
           game_over := true);

  (* End game logic *)
  if !game_over && is_key_pressed Key.H then (
    GameState.set_state Home;
    number_game_info := NumberGame.initial_game_info ();
    game_over := false;
    message := "")
