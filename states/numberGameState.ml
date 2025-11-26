open Raylib
open Game_logic

let number_game_info = ref (NumberGame.initial_game_info ())
let game_over = ref false

(** [number_game_run message] runs the number game, updating the [message] ref
    with game status *)
let number_game_run message =
  (* Title + instructions *)
  (* let img = Raylib.load_image "assets/clarkson_image.png" in
  let camel_texture = Raylib.load_texture_from_image img in
  Raylib.unload_image img (* free the image; texture stays *);
  Raylib.draw_texture camel_texture 100 200 Raylib.Color.white; *)
  draw_text "NUMBER GAME" 390 50 70 Color.blue;
  draw_rectangle_gradient_v 0 570 1300 300 Color.raywhite Color.gray;
  draw_text "Professor Clarkson" 40 600 30 Color.black;
  draw_text "I'm thinking of a number from 0 to 9. What am I thinking of?" 40
    660 20 Color.black;
  draw_text !message 200 200 20 Color.darkgray;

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
