open Raylib
open Game_logic

(** [load] loads required images *)
let load () = ()

(** [draw_background ()] draws the background for the camel game *)
let draw_background () =
  draw_rectangle 0 0 1300 800 Color.blue;
  draw_rectangle 0 450 1300 350 Color.brown

let draw_camel (camel : CamelGame.camel_state) =
  (* Draw camel as a rectangle *)
  draw_rectangle (int_of_float camel.x) (int_of_float camel.y) 50 30 Color.black

(** [draw_obstacle] draws an obstacle on the screen *)
let draw_obstacle (obstacle : CamelGame.obstacle) =
  draw_rectangle (int_of_float obstacle.x) (int_of_float obstacle.y)
    (int_of_float obstacle.width)
    (int_of_float obstacle.height)
    Color.green

(** [camel_game_run ()] runs the camel game, updating the game state accordingly
*)
let camel_game_info = ref (CamelGame.initial_game_info ())

(** [timer_initialized] tracks if the game timer has been started *)
let timer_initialized = ref false

(** [reset_game ()] resets the game state to start a new game *)
let reset_game () =
  camel_game_info := CamelGame.initial_game_info ();
  timer_initialized := false;
  CamelGame.reset_timer ()

(** [camel_game_run ()] runs the camel game, updating the game state accordingly
*)
let camel_game_run () =
  (* Initialize timer on first run *)
  if not !timer_initialized then (
    CamelGame.init_game_timer ();
    timer_initialized := true);

  draw_background ();
  (* draw camel *)
  draw_camel !camel_game_info.camel;
  (* draw obstacles *)
  List.iter draw_obstacle !(!camel_game_info.obstacles);

  (* draw timer *)
  let remaining_time = CamelGame.get_remaining_time () in
  draw_text
    ("Time: " ^ string_of_int (int_of_float remaining_time))
    50 50 30 Color.black;

  if !camel_game_info.game_over then (
    draw_text "GAME OVER" 400 150 70 Color.red;
    draw_text "Ouch! You hit an obstacle!" 350 200 50 Color.red;
    let coins_earned = CamelGame.get_coins_earned () in
    Inventory.earn coins_earned;
    draw_text
      ("Coins Earned: " ^ string_of_int coins_earned)
      350 300 40 Color.black;
    draw_text "Press R to restart or P to go back to pet" 300 350 30
      Color.darkgray;
    CamelGame.pause_timer ())
  else if CamelGame.game_won () then (
    draw_text "YOU WON!" 500 200 50 Color.green;
    let coins_earned = CamelGame.get_coins_earned () in
    Inventory.earn coins_earned;
    draw_text
      ("Coins Earned: " ^ string_of_int coins_earned)
      350 300 40 Color.black;
    draw_text "Press R to restart or P to go back to pet" 300 350 30
      Color.darkgray;
    CamelGame.pause_timer ())
  else (
    if
      (* jump input: set velocity when pressing space *)
      is_key_pressed Key.Space && !camel_game_info.camel.on_ground
    then (
      let c = !camel_game_info.camel in
      c.velocity <- -15.0;
      c.on_ground <- false);

    (* update camel physics *)
    CamelGame.camel_jump !camel_game_info.camel;

    (* spawn new obstacle if spawn timer elapsed *)
    let obs_list = !(!camel_game_info.obstacles) in
    if CamelGame.move_obstacle () then
      !camel_game_info.obstacles :=
        CamelGame.make_obstacle 40.0 50.0 :: obs_list;

    (* move and clean up obstacles *)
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
