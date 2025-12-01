open Raylib
open Game_logic
open GameState

let card_width = 112
let card_height = 150
let padding = 20
let board_x = 385
let board_y = 110
let card_x col = board_x + (col * (card_width + padding))
let card_y row = board_y + (row * (card_height + padding))
let back_texture = ref None
let bg_texture = ref None
let card_textures = ref [||]

let load_textures () =
  bg_texture := Some (load_texture "assets/match_bg.png");

  back_texture := Some (load_texture "assets/cards/back.png");

  let names =
    [|
      "circle";
      "heart";
      "hexagon";
      "oval";
      "pentagon";
      "square";
      "star";
      "triangle";
    |]
  in
  card_textures :=
    Array.map
      (fun name -> load_texture (Printf.sprintf "assets/cards/%s.png" name))
      names

let unload_textures () =
  Option.iter unload_texture !bg_texture;
  bg_texture := None;
  Option.iter unload_texture !back_texture;
  Array.iter unload_texture !card_textures

let draw_card row col (card : MemoryGame.card) =
  let x = card_x col in
  let y = card_y row in
  let rect =
    Rectangle.create (float x) (float y) (float card_width) (float card_height)
  in
  if card.matched then (
    draw_texture_rec
      (Array.get !card_textures card.value)
      (Rectangle.create 0. 0. (float card_width) (float card_height))
      (Vector2.create (float x) (float y))
      Color.white;
    draw_rectangle_lines_ex rect 3. Color.skyblue)
  else if card.flipped then
    draw_texture (Array.get !card_textures card.value) x y Color.white
  else
    match !back_texture with
    | Some tex -> draw_texture tex x y Color.white
    | None -> draw_rectangle_rec rect Color.gray

let cooldown = ref 0

let mouse_pressed state =
  if is_mouse_button_pressed MouseButton.Left && !cooldown = 0 then
    let mx = get_mouse_x () in
    let my = get_mouse_y () in
    for r = 0 to MemoryGame.size_of_grid - 1 do
      for c = 0 to MemoryGame.size_of_grid - 1 do
        let x = card_x c in
        let y = card_y r in
        if mx >= x && mx <= x + card_width && my >= y && my <= y + card_height
        then (
          let new_state, result = MemoryGame.flip (r, c) !state in
          state := new_state;
          match result with
          | Some true -> cooldown := 15
          | Some false -> cooldown := 25
          | None -> ())
      done
    done

let run_frame (state : MemoryGame.t ref) =
  (match !bg_texture with
  | Some tex -> draw_texture tex 0 0 Color.white
  | None -> ());

  if !cooldown > 0 then (
    cooldown := !cooldown - 1;
    if !cooldown = 0 then state := MemoryGame.hide !state);

  draw_text "Memory Match Game" 470 20 35 Color.black;
  draw_text "[R] Reset, [P] Back to PetCare" 20 20 20 Color.darkgray;
  draw_text
    ("Attempts: " ^ string_of_int (MemoryGame.get_attempts ()))
    20 60 20 Color.darkgray;

  for r = 0 to MemoryGame.size_of_grid - 1 do
    for c = 0 to MemoryGame.size_of_grid - 1 do
      draw_card r c (MemoryGame.get_card r c !state)
    done
  done;

  mouse_pressed state;

  if is_key_pressed Key.R || is_key_pressed Key.P then
    state := MemoryGame.reset ();

  if is_key_pressed Key.P then GameState.set_state PetCare;

  if MemoryGame.determine_win !state then (
    draw_text "YOU WIN!" 550 65 40 Color.blue;
    draw_text
      ("You completed it in "
      ^ string_of_int (MemoryGame.get_attempts ())
      ^ "\nattempts so you earn\n"
      ^ string_of_int (MemoryGame.determine_coins ())
      ^ " coins!")
      20 155 20 Color.black;

    if not !MemoryGame.reward_given then (
      Inventory.earn (MemoryGame.determine_coins ());
      MemoryGame.reward_given := true);

    if is_key_pressed Key.P then (
      MemoryGame.reward_given := false;
      GameState.set_state PetCare))
