open Raylib
open Game_logic
open GameState
open States

(**[pet] is the name of your pet*)
let pet =
  print_string "Enter your pet's name: ";
  flush stdout;
  let name = try read_line () with End_of_file -> "" in
  let name = if String.trim name = "" then "Camel" else name in
  ref (Pet_state.MyCamel.create name)

(**[actions_remaining] the amount of action remaining in current day*)
let actions_remaining = ref 2

(**[day] is the number of days in the game*)

let day = ref 1

(**[end_turn] ends the current turn and deducts from each stat. If a stat
   reaches 0, the state is set to [GameOver]*)
let end_turn () =
  pet := Pet_state.MyCamel.decrease_stat !pet;
  actions_remaining := 2;
  day := !day + 1;
  if not (Pet_state.MyCamel.is_alive !pet) then set_state GameOver

(**[action action] runs the [action] the player is taking*)
let action action =
  if !actions_remaining > 0 then
    match action with
    | Pet_state.MyCamel.PlayNumber ->
        actions_remaining := !actions_remaining - 1;
        set_state NumberGame;
        if !actions_remaining = 0 then end_turn ()
    | Pet_state.MyCamel.PlayMatching ->
        actions_remaining := !actions_remaining - 1;
        set_state MatchingGame;
        if !actions_remaining = 0 then end_turn ()
    | Pet_state.MyCamel.PlayCamel ->
        actions_remaining := !actions_remaining - 1;
        set_state CamelGame;
        if !actions_remaining = 0 then end_turn ()
    | Pet_state.MyCamel.PlayTarget ->
        actions_remaining := !actions_remaining - 1;
        set_state TargetGame;
        if !actions_remaining = 0 then end_turn ()
    | Pet_state.MyCamel.UseItem item ->
        actions_remaining := !actions_remaining - 1;
        pet := Pet_state.MyCamel.use_item !pet item;
        if !actions_remaining = 0 then end_turn ()
    | Pet_state.MyCamel.EndTurn ->
        actions_remaining := 0;
        end_turn ()

(**[load_states] loads the requires assets*)
let load_states () =
  MemoryGameState.load_textures ();
  ShopState.load ();
  NumberGameState.load ();
  TargetGameState.load ();
  CamelGameState.load ()

(*Main game loop*)
let () =
  (* Enable backtraces so we can print helpful diagnostics on error *)
  Printexc.record_backtrace true;

  let window_initialized = ref false in
  let home_texture : Raylib.Texture.t option ref = ref None in
  let game_over_texture : Raylib.Texture.t option ref = ref None in
  let pet_sim_texture : Raylib.Texture.t option ref = ref None in

  let safe_unload tex_opt =
    match tex_opt with
    | Some t -> ( try Raylib.unload_texture t with _ -> ())
    | None -> ()
  in

  let safe_close_window () =
    if !window_initialized then try Raylib.close_window () with _ -> ()
  in

  let cleanup_and_exit code =
    safe_unload !home_texture;
    safe_unload !pet_sim_texture;
    safe_unload !game_over_texture;
    safe_close_window ();
    (* ensure stdout/stderr flushed *)
    flush stdout;
    flush stderr;
    exit code
  in

  try
    Raylib.init_window 1300 800 "Camel Pet Simulator";
    window_initialized := true;
    Raylib.set_target_fps 60;

    (* load textures into option refs so we can clean them up on error *)
    home_texture := Some (Raylib.load_texture "assets/Home_Page.png");
    game_over_texture := Some (Raylib.load_texture "assets/game_over.png");
    pet_sim_texture := Some (Raylib.load_texture "assets/pet_sim.png");

    let message = ref "" in
    let pet_message = ref "" in
    let memory_state = ref (MemoryGame.init ()) in
    load_states ();

    while not (Raylib.window_should_close ()) do
      Raylib.begin_drawing ();
      Raylib.clear_background Color.raywhite;

      (match get_state () with
      (* Home logic goes here *)
      | Home ->
          (match !home_texture with
          | Some t -> Raylib.draw_texture t 0 0 Color.white
          | None -> ());
          (* draw_text "HOME PAGE" 300 100 40 Color.black; *)
          Raylib.draw_text "Press P to take care of your pet" 345 590 35
            Color.black;

          if Raylib.is_key_pressed Key.P then (
            set_state PetCare;
            pet_message := "")
      (* Number game logic goes here *)
      | NumberGame -> NumberGameState.number_game_run message
      | CamelGame -> CamelGameState.camel_game_run ()
      (* Put Shop graphics here *)
      | Shop -> ShopState.run_shop ()
      | TargetGame -> TargetGameState.run_game ()
      | Inventory ->
          InventoryState.run_inventory pet actions_remaining pet_message;
          (* Check if turn should end after using item in inventory *)
          if !actions_remaining = 0 then end_turn ()
      | PetCare ->
          (match !pet_sim_texture with
          | Some t -> Raylib.draw_texture t 0 0 Color.white
          | None -> ());
          PetGameState.pet_game_run pet day actions_remaining pet_message;
          PetGameState.state_of_game action pet_message message
      | MatchingGame -> MemoryGameState.run_frame memory_state
      | GameOver ->
          (match !game_over_texture with
          | Some t -> Raylib.draw_texture t 0 0 Color.white
          | None -> ());
          Raylib.draw_text
            ("Survived Days: " ^ string_of_int !day ^ "\nPress R to Restart")
            750 620 30 Color.darkgray;
          if Raylib.is_key_pressed Key.R then (
            pet := Pet_state.MyCamel.create "Camel";
            actions_remaining := 2;
            day := 1;
            set_state Home));

      Raylib.end_drawing ()
    done;

    (* Normal cleanup *)
    safe_unload !home_texture;
    safe_unload !pet_sim_texture;
    safe_unload !game_over_texture;
    Raylib.close_window ();
    window_initialized := false
  with exn ->
    let exn_str = Printexc.to_string exn in
    let bt = Printexc.get_backtrace () in
    Printf.eprintf "\nAn unexpected error occurred: %s\n" exn_str;
    if bt <> "" then Printf.eprintf "Backtrace:\n%s\n" bt;
    Printf.eprintf
      "Helpful hints: check that all asset files exist under `assets/` and\n\
       \tthat Raylib is installed and accessible.\n";
    Printf.eprintf
      "If the problem persists, run the program under a debugger or\n\
       \topen an issue including the backtrace above.\n";
    flush stderr;
    cleanup_and_exit 1
