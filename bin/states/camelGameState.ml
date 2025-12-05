open Raylib
open Game_logic

(** [camel_texture] stores the loaded camel image texture *)
let camel_texture = ref None

(** [cactus_texture] stores the loaded cactus image texture *)
let cactus_texture = ref None

(** [bg_texture] stores the background texture *)
let bg_texture = ref None

(** [load] loads required images *)
let load () =
  let bg_img = load_image "assets/Jumping_bg.png" in
  bg_texture := Some (load_texture_from_image bg_img);
  unload_image bg_img;
  let camel_img = load_image "assets/camel_image.png" in
  camel_texture := Some (load_texture_from_image camel_img);
  unload_image camel_img;

  let cactus_img = load_image "assets/cactus_image.png" in
  cactus_texture := Some (load_texture_from_image cactus_img);
  unload_image cactus_img

(** [draw_background ()] draws the background for the camel game *)
let draw_background () =
  (match !bg_texture with
  | Some tex -> draw_texture tex 0 0 Color.white
  | None -> ());

  draw_text "Jumping Camel" 500 50 40 Color.black;
  draw_text "Press SPACE to jump" 900 50 30 Color.darkgray

(** [draw_camel camel] draws the camel on the screen *)
let draw_camel (camel : CamelGame.camel_state) =
  match !camel_texture with
  | Some tex ->
      draw_texture_ex tex (Vector2.create camel.x camel.y) 0. 0.1 Color.white
  | None ->
      (* Fallback to rectangle if texture not loaded *)
      draw_rectangle (int_of_float camel.x) (int_of_float camel.y) 50 30
        Color.black

(** [draw_obstacle] draws an obstacle on the screen *)
let draw_obstacle (obstacle : CamelGame.obstacle) =
  match !cactus_texture with
  | Some tex ->
      draw_texture_ex tex
        (Vector2.create obstacle.x obstacle.y)
        0. 0.1 Color.white
  | None ->
      draw_rectangle (int_of_float obstacle.x) (int_of_float obstacle.y)
        (int_of_float obstacle.width)
        (int_of_float obstacle.height)
        Color.green

(** [camel_game_run ()] runs the camel game, updating the game state accordingly
*)
let camel_game_info = ref (CamelGame.initial_game_info ())

(** [timer_initialized] tracks if the game timer has been started *)
let timer_initialized = ref false

(** [coins_awarded] tracks if coins have been awarded for this game *)
let coins_awarded = ref false

(** [reset_game ()] resets the game state to start a new game *)
let reset_game () =
  camel_game_info := CamelGame.initial_game_info ();
  timer_initialized := false;
  coins_awarded := false;
  CamelGame.reset_timer ()

(** [game_over_text ()] displays the game over messages *)
let game_over_text () =
  draw_text "GAME OVER" 400 150 70 Color.red;
  draw_text "Ouch! You hit an obstacle!" 350 200 50 Color.red;
  draw_text "Press R to restart or P to go back to pet" 300 350 30
    Color.darkgray

(** [game_won_text ()] displays the game won messages *)
let game_won_text () =
  draw_text "YOU WON!" 500 220 50 Color.green;
  draw_text "You have earned 30 coins!" 400 270 30 Color.darkgray;
  draw_text "Press R to restart or P to go back to pet" 300 370 30
    Color.darkgray

(** [camel_game_run ()] runs the camel game, updating the game state accordingly
*)
let camel_game_run () =
  (* Initialize timer on first run *)
  if not !timer_initialized then (
    CamelGame.init_game_timer ();
    timer_initialized := true);

  draw_background ();
  draw_camel !camel_game_info.camel;
  List.iter draw_obstacle !(!camel_game_info.obstacles);

  let remaining_time = CamelGame.get_remaining_time () in
  draw_text
    ("Time: " ^ string_of_int (int_of_float remaining_time))
    50 50 30 Color.black;

  if !camel_game_info.game_over then (
    game_over_text ();
    CamelGame.pause_timer ())
  else if CamelGame.game_won () then (
    if not !coins_awarded then (
      Inventory.earn 30;
      coins_awarded := true);
    game_won_text ();
    CamelGame.pause_timer ())
  else (
    if is_key_pressed Key.Space && !camel_game_info.camel.on_ground then (
      let c = !camel_game_info.camel in
      c.velocity <- -15.0;
      c.on_ground <- false);

    CamelGame.camel_jump !camel_game_info.camel;

    let obs_list = !(!camel_game_info.obstacles) in
    if CamelGame.spawn_obstacle () then
      !camel_game_info.obstacles :=
        CamelGame.make_obstacle 50.0 70.0 :: obs_list;

    let current_obstacles = !(!camel_game_info.obstacles) in
    CamelGame.move_obstacles current_obstacles;
    let remaining = CamelGame.delete_obstacles current_obstacles in
    !camel_game_info.obstacles := remaining;

    if
      CamelGame.check_collision !camel_game_info.camel
        !(!camel_game_info.obstacles)
    then !camel_game_info.game_over <- true);

  if is_key_pressed Key.P then GameState.set_state PetCare
  else if
    (!camel_game_info.game_over || CamelGame.game_won ())
    && (is_key_pressed Key.R || is_key_pressed Key.P)
  then reset_game ()
