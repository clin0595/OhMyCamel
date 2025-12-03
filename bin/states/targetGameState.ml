open Raylib
open Game_logic
open TargetGame

(**[bg_tex] is the background texture*)
let bg_tex : Texture.t option ref = ref None

(**[up_arrow_tex] is the up arrow texture*)
let up_arrow_tex : Texture.t option ref = ref None

(**[down_arrow_tex] is the down arrow texture*)
let down_arrow_tex : Texture.t option ref = ref None

(**[right_arrow_tex] is the right arrow texture*)
let right_arrow_tex : Texture.t option ref = ref None

(**[left_arrow_tex] is the left arrow texture*)
let left_arrow_tex : Texture.t option ref = ref None

(**[load_helper image_path bind] loads the texture from the image given by
   [image_path] and binds it to [bind]*)
let load_helper image_path bind =
  let image = load_image image_path in
  let tex = load_texture_from_image image in

  unload_image image;
  bind := Some tex

let load () =
  load_helper "assets/target_game/target_game_bg.png" bg_tex;
  load_helper "assets/target_game/up_arrow.png" up_arrow_tex;
  load_helper "assets/target_game/down_arrow.png" down_arrow_tex;
  load_helper "assets/target_game/left_arrow.png" left_arrow_tex;
  load_helper "assets/target_game/right_arrow.png" right_arrow_tex

(**[draw_arrow direction x y] draws the arrow of [direction] onto view at (x,y)*)
let draw_arrow direction x y =
  let draw_arrow tex = draw_texture (Option.get !tex) x y Color.white in
  match direction with
  | Up -> draw_arrow up_arrow_tex
  | Down -> draw_arrow down_arrow_tex
  | Left -> draw_arrow left_arrow_tex
  | Right -> draw_arrow right_arrow_tex

(**[draw_target t] draws target [t] onto view*)
let draw_target t =
  let circle r color =
    draw_circle
      (int_of_float (Vector2.x t.location))
      (int_of_float (Vector2.y t.location))
      r color
  in
  let base_target color =
    circle t.radius Color.white;
    circle (t.radius -. 5.0) color;
    draw_ring
      (Vector2.create (Vector2.x t.location) (Vector2.y t.location))
      (t.radius +. (t.life *. 15.0))
      (t.radius -. 6.0 +. (t.life *. 15.0))
      0.0 360.0 48 color
  in
  match t.flick with
  | None -> base_target Color.pink
  | Some d ->
      base_target Color.blue;
      draw_arrow d
        (int_of_float (Vector2.x t.location -. t.radius))
        (int_of_float (Vector2.y t.location -. t.radius))

(**[draw_targets_to_view] draws all active targets onto view*)
let draw_targets_to_view () =
  List.iter (fun t -> draw_target t) (get_current_targets ())

(**[draw_combos] draws all active combos onto view*)
let draw_combos () =
  List.iter
    (fun c ->
      let fading_color =
        Color.create 255 0 136 (int_of_float (c.remaining_time *. 255.))
      in
      draw_text (string_of_int c.number) 1150 60 100 fading_color)
    (get_current_combos ())

(**[main_menu] draws the main menu onto view*)
let main_menu () =
  clear_background Color.black;
  let click_target =
    { med_target with location = Vector2.create 275. 325.; life = 1. }
  in
  let flick_target =
    { right_flick with location = Vector2.create 275. 500.; life = 1. }
  in
  draw_text "Dune!" 160 100 100 Color.white;
  draw_target click_target;
  draw_text
    "Pink targets are clicking targets. \n\n\nClick on these to score points"
    425 275 40 Color.white;
  draw_target flick_target;
  draw_text
    "Blue targets are flicking targets. \n\n\n\
     Flick in the right direction\n\n\n\
     to score points"
    425 450 40 Color.white;
  draw_text "Press space to start" 160 625 40 Color.white;
  if Raylib.is_key_pressed Raylib.Key.Space then set_state Ongoing

(**[draw_healthbar] draws the health bar onto view*)
let draw_healthbar () =
  let health_color =
    if get_remaining_lives () > 3 then Color.green
    else if get_remaining_lives () > 1 then Color.yellow
    else Color.red
  in
  draw_rectangle 0 0 (260 * get_remaining_lives ()) 10 health_color

(**[process_click] processes the players click inputs based on whether the click
   is a click or a release. If the player released the left mouse button, the
   players click point and release point will be used to detect whether a flick
   is made and check whether a target has been successfully hit.*)
let process_click () =
  if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
    set_click (get_mouse_x ()) (get_mouse_y ()) Click;
  if Raylib.is_mouse_button_down Raylib.MouseButton.Left then
    set_click (get_mouse_x ()) (get_mouse_y ()) Release;
  if Raylib.is_mouse_button_released Raylib.MouseButton.Left then
    let flick = detect_flick (get_frame_time ()) in
    check_success_targets (get_current_targets ()) flick

(**[game_play] runs the core game, generating and remove targets and combos from
   view, and processing user inputs. If the user runs out of lives, the game's
   state is switched to [EndGame]*)
let game_play () =
  adjust_spawn_time (get_frame_time ());
  draw_texture (Option.get !bg_tex) 0 0 Color.white;
  draw_text ("Score: " ^ string_of_int (get_score ())) 60 60 50 Color.white;
  draw_healthbar ();
  generate_target ();
  process_click ();
  draw_targets_to_view ();
  process_targets (get_frame_time ());
  remove_dead_targets ();
  remove_faded_combo ();
  draw_combos ();
  process_combos (get_frame_time ());
  if get_remaining_lives () <= 0 then set_state EndGame

(**[game_over] draws the game over screen on to view, displaying the amount of
   coins earned.*)
let game_over () =
  draw_texture (Option.get !bg_tex) 0 0 Color.white;
  draw_text "Game Over" 260 250 100 Color.white;
  draw_text
    ("You earned " ^ string_of_int (calculate_earnings ()) ^ " coins!")
    260 400 50 Color.white;
  draw_text "Press P to return Home" 260 515 50 Color.white

let run_game () =
  if get_state () = Menu then main_menu ();
  if get_state () = Ongoing then game_play ();
  if get_state () = EndGame then game_over ();
  if is_key_pressed Key.P then (
    reset_game ();
    GameState.set_state PetCare)
