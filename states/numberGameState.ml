open Raylib
open Game_logic

(** [number_game_info] is the current state of the number game *)
let number_game_info = ref (NumberGame.initial_game_info ())

(** [game_over] indicates whether the game is over *)
let game_over = ref false

(** [clarkson_texture] is the texture for Professor Clarkson's image *)
let clarkson_texture : Texture.t option ref = ref None

(** [win_clarkson_texture] is the texture for Professor Clarkson's winning image
*)
let win_clarkson_texture : Texture.t option ref = ref None

let game_texture : Texture.t option ref = ref None
let gameover_texture : Texture.t option ref = ref None

(** [load] loads the Clarkson image and background*)
let load () =
  let clarkson_image = load_image "assets/clarkson_image.png" in

  let tex1 = load_texture_from_image clarkson_image in
  unload_image clarkson_image;
  clarkson_texture := Some tex1;

  let win_clarkson_image = load_image "assets/win_clarkson_image.png" in
  let tex2 = load_texture_from_image win_clarkson_image in
  unload_image win_clarkson_image;
  win_clarkson_texture := Some tex2;

  let game_image = load_image "assets/number_game_bg.png" in

  let texbg1 = load_texture_from_image game_image in
  unload_image game_image;
  game_texture := Some texbg1;

  let gameover_image = load_image "assets/number_game_bg_win.png" in

  let texbg2 = load_texture_from_image gameover_image in
  unload_image gameover_image;
  gameover_texture := Some texbg2

(** [draw_clarkson ()] draws the image of Professor Clarkson on the screen. *)
let draw_clarkson () =
  let tex = if !game_over then !win_clarkson_texture else !clarkson_texture in
  match tex with
  | Some t -> draw_texture_ex t (Vector2.create 350. 100.) 0. 0.15 Color.white
  | None -> draw_text "No texture loaded" 50 50 20 Color.red

(** [draw_background ()] draws the background on the screen. *)
let draw_background () =
  let tex = if !game_over then !gameover_texture else !game_texture in
  match tex with
  | Some t -> draw_texture t 0 0 Color.white
  | None -> draw_text "No texture loaded" 50 50 20 Color.red

(** [draw_UI ()] draws the static UI elements of the number game. *)

let draw_UI () =
  draw_background ();
  draw_clarkson ();
  draw_text "NUMBER GAME" 390 50 70 Color.blue;

  draw_rectangle_gradient_v 0 650 1300 200 Color.white Color.lightgray;
  draw_text "Professor Clarkson" 40 670 30 Color.black

(** [number_game_run message] runs the number game, updating the UI. *)
let number_game_run message =
  draw_UI ();

  if !message = "" then
    draw_text "I'm thinking of a number from 0 to 9..." 40 720 20 Color.black
  else draw_text !message 40 720 20 Color.darkgray;

  if !game_over then draw_text "Press P to go back" 270 400 20 Color.darkgray;

  (if not !game_over then
     let key = get_key_pressed () in
     if key >= Key.Zero && key <= Key.Nine then
       let guess = Key.to_int key - Key.to_int Key.Zero in
       let result = NumberGame.guess_logic !number_game_info guess in

       match result with
       | NumberGame.Correct coins ->
           message :=
             Printf.sprintf
               "That's correct! I am impressed.\n\
                Here's %d coins as a reward. You now have %d coins in total."
               coins
               (Inventory.getBalance () + coins);
           Inventory.earn coins;
           game_over := true
       | NumberGame.Incorrect tries ->
           message :=
             Printf.sprintf "Incorrect! You have %d tries remaining." tries
       | NumberGame.Game_over n ->
           message :=
             Printf.sprintf
               "Game over! The number was %d. Better luck next time!" n;
           game_over := true);

  if !game_over && is_key_pressed Key.P then (
    GameState.set_state PetCare;
    number_game_info := NumberGame.initial_game_info ();
    game_over := false;
    message := "")
