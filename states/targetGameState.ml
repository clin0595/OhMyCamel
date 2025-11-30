open Raylib
open Game_logic
open TargetGame

let bg_tex : Texture.t option ref = ref None
let up_arrow_tex : Texture.t option ref = ref None
let down_arrow_tex : Texture.t option ref = ref None
let right_arrow_tex : Texture.t option ref = ref None
let left_arrow_tex : Texture.t option ref = ref None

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

let draw_arrow direction x y =
  let draw_arrow tex = draw_texture (Option.get !tex) x y Color.white in
  match direction with
  | Up -> draw_arrow up_arrow_tex
  | Down -> draw_arrow down_arrow_tex
  | Left -> draw_arrow left_arrow_tex
  | Right -> draw_arrow right_arrow_tex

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

let draw_targets_to_view () =
  List.iter (fun t -> draw_target t) (get_current_targets ())

let draw_combos () =
  List.iter
    (fun c ->
      let fading_color =
        Color.create 255 0 136 (int_of_float (c.remaining_time *. 255.))
      in
      draw_text (string_of_int c.number) 1150 60 100 fading_color;
      c.remaining_time <- c.remaining_time -. Raylib.get_frame_time ())
    (get_current_combos ())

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

let draw_healthbar () =
  let health_color =
    if get_remaining_lives () > 3 then Color.green
    else if get_remaining_lives () > 1 then Color.yellow
    else Color.red
  in
  draw_rectangle 0 0 (260 * get_remaining_lives ()) 10 health_color

let process_click () =
  if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then set_click Click;
  if Raylib.is_mouse_button_down Raylib.MouseButton.Left then set_click Release;
  if Raylib.is_mouse_button_released Raylib.MouseButton.Left then
    let flick = detect_flick () in
    check_success_targets (get_current_targets ()) flick

let game_play () =
  adjust_spawn_time ();
  draw_texture (Option.get !bg_tex) 0 0 Color.white;
  draw_text ("Score: " ^ string_of_int (get_score ())) 60 60 50 Color.white;
  draw_healthbar ();
  generate_target ();
  process_click ();
  draw_targets_to_view ();
  process_targets ();
  remove_dead_targets ();
  remove_faded_combo ();
  draw_combos ();
  if get_remaining_lives () <= 0 then set_state EndGame;
  if get_state () = EndGame then generate_target ()

let game_over () =
  draw_texture (Option.get !bg_tex) 0 0 Color.white;
  draw_text "Game Over" 260 250 100 Color.white;
  draw_text
    ("You earned " ^ string_of_int (calculate_earnings ()) ^ " coins!")
    260 400 50 Color.white;
  draw_text "Press P to return Home" 260 515 50 Color.white;
  if Raylib.is_key_pressed Raylib.Key.P then reset_game ()

let run_game () =
  if get_state () = Menu then main_menu ();
  if get_state () = Ongoing then game_play ();
  if get_state () = EndGame then game_over ();
  if is_key_pressed Key.P then GameState.set_state PetCare
