open Raylib
open Game_logic
open GameState

(* ---- Layout config ---- *)
let card_width = 112
let card_height = 150
let padding = 20
let board_x = 385
let board_y = 110
let card_x col = board_x + (col * (card_width + padding))
let card_y row = board_y + (row * (card_height + padding))

(* ---- Load textures ---- *)
let back_texture = ref None
let card_textures = ref [||]

let load_textures () =
  (* Load back of the card *)
  back_texture := Some (load_texture "assets/cards/back.png");

  (* Load card face textures *)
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
  Option.iter unload_texture !back_texture;
  Array.iter unload_texture !card_textures

(* ---- Draw a single card ---- *)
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
    draw_rectangle_lines_ex rect 4. Color.green)
  else if card.flipped then
    draw_texture (Array.get !card_textures card.value) x y Color.white
  else
    match !back_texture with
    | Some tex -> draw_texture tex x y Color.white
    | None -> draw_rectangle_rec rect Color.gray

(* ---- State for handling flips cooldown ---- *)
let cooldown = ref 0

(* ---- Frame update function ---- *)
let run_frame (state : MemoryGame.t ref) =
  (* Decrease cooldown *)
  if !cooldown > 0 then (
    cooldown := !cooldown - 1;
    if !cooldown = 0 then state := MemoryGame.hide !state);

  (* Draw UI *)
  draw_text "Memory Match Game" 470 20 35 Color.black;
  draw_text "[R] Reset, [P] Back to PetCare" 20 20 20 Color.darkgray;

  (* Draw all cards *)
  for r = 0 to MemoryGame.size_of_grid - 1 do
    for c = 0 to MemoryGame.size_of_grid - 1 do
      draw_card r c (MemoryGame.get_card r c !state)
    done
  done;

  (if is_mouse_button_pressed MouseButton.Left && !cooldown = 0 then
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
     done);

  (* Reset game *)
  if is_key_pressed Key.R || is_key_pressed Key.P then
    state := MemoryGame.reset ();

  (* Return to PetCare anytime *)
  if is_key_pressed Key.P then GameState.set_state PetCare;

  (* Win condition *)
  if MemoryGame.determine_win !state then (
    draw_text "YOU WIN!" 550 70 40 Color.blue;
    if is_key_pressed Key.P then GameState.set_state PetCare)
