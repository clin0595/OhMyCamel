open OUnit2
open Game_logic
open CamelGame
open TargetGame
open Item
open Inventory

(* Printer for lists of strings used in several tests *)
let string_list_printer l = "[" ^ String.concat "; " l ^ "]"

(**[direction_to_string dir] converts a direction option to string for testing
   purposes*)

let camel_game_test =
  "Test Suite for Camel Game"
  >::: [
         ( "CamelGame: initial_game_info has expected defaults" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           assert_equal ~printer:string_of_float 140.0 initial_info.camel.x;
           assert_equal ~printer:string_of_float 400.0 initial_info.camel.y;
           assert_equal ~printer:string_of_bool true
             initial_info.camel.on_ground;
           assert_equal ~printer:string_of_int 0 initial_info.score;
           assert_equal ~printer:string_of_bool false initial_info.game_over;
           assert_equal ~printer:string_of_int 0
             (List.length !(initial_info.obstacles));
           match initial_info.game with
           | CamelGame.Playing -> ()
           | _ -> assert_failure "Expected Playing state" );
         ( "CamelGame: make_obstacle sets starting x and speed " >:: fun _ ->
           let obst = CamelGame.make_obstacle 50.0 30.0 in
           assert_equal ~printer:string_of_float 1500.0 obst.x;
           assert_equal ~printer:string_of_float 420.0 obst.y;
           assert_equal ~printer:string_of_float 50.0 obst.width;
           assert_equal ~printer:string_of_float 30.0 obst.height;
           assert_equal ~printer:string_of_float 7.0 obst.speed );
         ( "CamelGame: move_obstacles moves obstacles left by their speed "
         >:: fun _ ->
           let obst = CamelGame.make_obstacle 10.0 10.0 in
           let before = obst.x in
           CamelGame.move_obstacles [ obst ];
           assert_equal ~printer:string_of_bool true (obst.x < before);
           assert_equal ~printer:string_of_bool true
             (abs_float (before -. obst.x -. obst.speed) < 1e-6) );
         ( "CamelGame: delete_obstacles removes off-screen obstacles"
         >:: fun _ ->
           let on_screen =
             { x = 100.0; y = 420.0; width = 20.0; height = 20.0; speed = 1. }
           in
           let off_screen =
             { x = -50.0; y = 420.0; width = 20.0; height = 20.0; speed = 1. }
           in
           let filtered =
             CamelGame.delete_obstacles [ on_screen; off_screen ]
           in
           assert_equal ~printer:string_of_int 1 (List.length filtered);
           assert_equal ~printer:string_of_bool true
             (List.exists (fun o -> o.x = on_screen.x) filtered) );
         ( "CamelGame: check_collision detects overlapping obstacles"
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           let obst =
             { x = 170.; y = 410.; width = 30.; height = 30.; speed = 5. }
           in
           assert_equal ~printer:string_of_bool true
             (CamelGame.check_collision camel [ obst ]) );
         ( "CamelGame: check_collision returns false when no overlap "
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           let obst =
             { x = 1000.; y = 410.; width = 30.; height = 30.; speed = 5. }
           in
           assert_equal ~printer:string_of_bool false
             (CamelGame.check_collision camel [ obst ]) );
         ( "CamelGame: camel_jump when in-air increases y" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           camel.y <- 350.;
           camel.on_ground <- false;
           camel.velocity <- 0.;
           CamelGame.camel_jump camel;
           assert_equal ~printer:string_of_bool true (camel.y > 350.);
           assert_equal ~printer:string_of_bool true (not camel.on_ground) );
         ( "CamelGame: camel_jump resets to ground" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           camel.on_ground <- true;
           camel.velocity <- 0.;
           camel.y <- 400.;
           CamelGame.camel_jump camel;
           assert_equal ~printer:string_of_float 400.0 camel.y;
           assert_equal ~printer:string_of_float 0.0 camel.velocity;
           assert_equal ~printer:string_of_bool true camel.on_ground );
         ( "CamelGame: init_game_timer initializes the timer" >:: fun _ ->
           CamelGame.init_game_timer ();
           let remaining = CamelGame.get_remaining_time () in
           assert_equal ~printer:string_of_bool true (remaining > 0.0) );
         ( "CamelGame: get_remaining_time returns valid value" >:: fun _ ->
           CamelGame.init_game_timer ();
           let remaining = CamelGame.get_remaining_time () in
           assert_equal ~printer:string_of_bool true (remaining >= 0.0);
           assert_equal ~printer:string_of_bool true (remaining <= 30.0) );
         ( "CamelGame: pause_timer pauses timer" >:: fun _ ->
           CamelGame.init_game_timer ();
           let before_pause = CamelGame.get_remaining_time () in
           CamelGame.pause_timer ();
           let after_pause = CamelGame.get_remaining_time () in
           assert_equal ~printer:string_of_bool true
             (abs_float (before_pause -. after_pause) < 0.1) );
         ( "CamelGame: reset_timer resets paused timer" >:: fun _ ->
           CamelGame.init_game_timer ();
           CamelGame.pause_timer ();
           CamelGame.reset_timer ();
           let remaining = CamelGame.get_remaining_time () in
           assert_equal ~printer:string_of_bool true (remaining > 0.0) );
         ( "CamelGame: game_won returns false if timer did not end" >:: fun _ ->
           CamelGame.init_game_timer ();
           CamelGame.reset_timer ();
           assert_equal ~printer:string_of_bool false (CamelGame.game_won ()) );
         ( "CamelGame: spawn_obstacle runs" >:: fun _ ->
           let _ = CamelGame.spawn_obstacle () in
           () );
       ]

let number_game_test =
  "Test Suite for Number Game"
  >::: [
         ( "NumberGame: initial_game_info sets attempts to 3" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           assert_equal ~printer:string_of_int initial_info.attempts_remaining 3
         );
         ( "NumberGame: correct guess on first try should leave 3 attempts \
            left remaining and award 13 coins"
         >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let correct_num = initial_info.correct_number in
           match NumberGame.guess_logic initial_info correct_num with
           | NumberGame.Correct coins ->
               assert_equal ~printer:string_of_int coins 13;
               assert_equal ~printer:string_of_int
                 initial_info.attempts_remaining 3
           | _ -> assert_failure "Expected Correct result" );
         ( "NumberGame: correct guess on second try should leave 2 attempts \
            left remaining and award 12 coins"
         >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let correct_num = initial_info.correct_number in
           let _ =
             NumberGame.guess_logic initial_info
               (if correct_num = 0 then 1 else 0)
           in
           match NumberGame.guess_logic initial_info correct_num with
           | NumberGame.Correct coins ->
               assert_equal ~printer:string_of_int coins 12;
               assert_equal ~printer:string_of_int
                 initial_info.attempts_remaining 2
           | _ -> assert_failure "Expected Correct result" );
         ( "NumberGame: incorrect guess first try should leave 1 attempt left \
            remaining and award 11 coins"
         >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let wrong_guess = if initial_info.correct_number = 0 then 5 else 0 in
           match NumberGame.guess_logic initial_info wrong_guess with
           | NumberGame.Incorrect remaining ->
               assert_equal ~printer:string_of_int remaining 2;
               assert_equal ~printer:string_of_int
                 initial_info.attempts_remaining 2
           | _ -> assert_failure "Expected Incorrect result" );
         ( "NumberGame: incorrect guess second try" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let wrong_num = if initial_info.correct_number = 0 then 1 else 0 in
           let _ = NumberGame.guess_logic initial_info wrong_num in
           match NumberGame.guess_logic initial_info wrong_num with
           | NumberGame.Incorrect remaining ->
               assert_equal ~printer:string_of_int remaining 1;
               assert_equal ~printer:string_of_int
                 initial_info.attempts_remaining 1
           | _ -> assert_failure "Expected Incorrect result" );
         ( "NumberGame: game over after three wrong guesses" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let wrong_num = if initial_info.correct_number = 0 then 1 else 0 in
           let another_wrong =
             if initial_info.correct_number = 1 then 2 else 1
           in
           let yet_another_wrong =
             if initial_info.correct_number = 2 then 3 else 2
           in
           let _ = NumberGame.guess_logic initial_info wrong_num in
           let _ = NumberGame.guess_logic initial_info another_wrong in
           match NumberGame.guess_logic initial_info yet_another_wrong with
           | NumberGame.Game_over correct ->
               assert_equal ~printer:string_of_int correct
                 initial_info.correct_number;
               assert_equal ~printer:string_of_int
                 initial_info.attempts_remaining 0
           | _ -> assert_failure "Expected Game_over result" );
         ( "NumberGame: attempts decrement correctly" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           assert_equal ~printer:string_of_int initial_info.attempts_remaining 3;
           let wrong_num = if initial_info.correct_number = 0 then 1 else 0 in
           let _ = NumberGame.guess_logic initial_info wrong_num in
           assert_equal ~printer:string_of_int initial_info.attempts_remaining 2;
           let _ = NumberGame.guess_logic initial_info wrong_num in
           assert_equal ~printer:string_of_int initial_info.attempts_remaining 1
         );
         ( "NumberGame: correct number is in valid range" >:: fun _ ->
           for _ = 1 to 10 do
             let initial_info = NumberGame.initial_game_info () in
             assert_equal ~printer:string_of_bool true
               (initial_info.correct_number >= 0
               && initial_info.correct_number <= 9)
           done );
       ]

(**[generate_target_five] generates 5 random targets*)
let generate_target_five () =
  TargetGame.set_spawn_interval 0.;
  for _ = 0 to 4 do
    TargetGame.generate_target ()
  done

(**[sucessful_click t] successfully clicks on target [t]*)
let sucessful_click t =
  TargetGame.set_click
    (int_of_float (Raylib.Vector2.x t.location))
    (int_of_float (Raylib.Vector2.y t.location))
    Click;
  let x =
    if t.flick = Some Left then -50 else if t.flick = Some Right then 50 else 0
  in
  let y =
    if t.flick = Some Up then -50 else if t.flick = Some Down then 50 else 0
  in

  TargetGame.set_click
    (int_of_float (Raylib.Vector2.x t.location) + x)
    (int_of_float (Raylib.Vector2.y t.location) + y)
    Release;
  check_success_targets [ t ] (TargetGame.detect_flick 0.16)

(**[five_non_random_targets] generates 5 medium targets*)
let five_non_random_targets () =
  let add_new_target x y =
    TargetGame.add_target
      {
        TargetGame.med_target with
        clicked = true;
        location = Raylib.Vector2.create x y;
      }
  in
  add_new_target 1. 1.;
  add_new_target 100. 100.;
  add_new_target 500. 500.;
  add_new_target 100. 500.;
  add_new_target 1000. 500.

(**[simulate_game] simulates a game where 5 non-random targets are successfully
   clicked*)
let simulate_game () =
  TargetGame.set_state Ongoing;
  five_non_random_targets ();
  List.iter (fun t -> sucessful_click t) (TargetGame.get_current_targets ())

let target_game_test =
  "Test Suite target game"
  >::: [
         ( "Flicks only past a certain speed and distance threshold are \
            registered"
         >:: fun _ ->
           TargetGame.set_state Menu;
           let create_test x y x' y' time expected =
             TargetGame.set_click x y Click;
             TargetGame.set_click x' y' Release;
             assert_equal ~printer:direction_to_string expected
               (detect_flick time)
           in
           (*Clicks does not register in Menu State*)
           create_test 1 1 10000 10000 1. None;
           (*Clicks only registers in Menu State*)
           TargetGame.set_state Ongoing;
           (*Change in movement is not enough to register as a flick*)
           create_test 0 0 10 0 0.016 None;
           (*No change in time*)
           create_test 0 0 10 0 0. None;
           (*valid flicks*)
           create_test 0 0 50 0 0.016 (Some Right);
           create_test 0 0 (-50) 0 0.016 (Some Left);
           create_test 50 50 50 0 0.016 (Some Up);
           create_test 0 0 0 50 0.016 (Some Down) );
         ( "generated targets do not overlap active targets" >:: fun _ ->
           generate_target_five ();
           let targets = TargetGame.get_current_targets () in
           List.iteri
             (fun i t ->
               List.iteri
                 (fun j t' ->
                   if i < j then
                     assert_bool "collision detected"
                       (not
                          (Raylib.check_collision_circles t.location t.radius
                             t'.location t'.radius)))
                 targets)
             targets );
         ( "target life reduces based on time passed" >:: fun _ ->
           generate_target_five ();
           TargetGame.process_targets 2.;
           let get_original_health t =
             match t.radius with
             | 30. -> 2.
             | 50. -> if t.flick <> None then 10. else 3.
             | _ -> 4.
           in
           List.iter
             (fun t ->
               assert_equal ~printer:string_of_float
                 (get_original_health t -. 2.)
                 t.life)
             (TargetGame.get_current_targets ()) );
         ( "successfully clicked or flicked targets are flagged and removed"
         >:: fun _ ->
           TargetGame.set_state Ongoing;
           generate_target_five ();
           List.iter
             (fun t ->
               sucessful_click t;
               assert_bool "click not detected" t.clicked)
             (TargetGame.get_current_targets ());
           TargetGame.remove_dead_targets ();
           assert_bool "not empty" (get_current_targets () = []) );
         ( "Unsuccessful clicked or flicked targets are not flagged and removed"
         >:: fun _ ->
           TargetGame.set_state Ongoing;
           generate_target_five ();
           List.iter
             (fun t ->
               TargetGame.set_click (-5000) (-5000) Click;
               TargetGame.set_click (-5000) (-5000) Release;
               check_success_targets [ t ] (TargetGame.detect_flick 0.16);
               assert_bool "click detected" (not t.clicked))
             (TargetGame.get_current_targets ());
           TargetGame.remove_dead_targets ();
           assert_bool "empty" (get_current_targets () <> []) );
         ( "Combos's remaining life decreases over time and are removed when \
            remaining time hits 0"
         >:: fun _ ->
           simulate_game ();
           let test_combo time =
             TargetGame.process_combos time;
             List.iter
               (fun c ->
                 assert_equal ~printer:string_of_float (1.0 -. time)
                   c.remaining_time)
               (TargetGame.get_current_combos ())
           in
           (*combo removed when remaining time hits 0*)
           test_combo 1.0;
           TargetGame.remove_faded_combo ();
           simulate_game ();
           test_combo 0.2 );
         ( "Score updates based on the points earned and current combo"
         >:: fun _ ->
           TargetGame.reset_game ();
           simulate_game ();
           TargetGame.remove_dead_targets ();
           assert_equal ~printer:string_of_int 275 (TargetGame.get_score ()) );
         ( "adjust_spawn_time decreases spawn time after a certain amount of \
            time"
         >:: fun _ ->
           TargetGame.set_spawn_interval 1.0;
           TargetGame.adjust_spawn_time 1.0;
           assert_equal ~printer:string_of_float 1.0
             (TargetGame.get_spawn_interval ());
           TargetGame.adjust_spawn_time 4.1;
           assert_equal ~printer:string_of_float 0.9
             (TargetGame.get_spawn_interval ()) );
         ( "calculate_earnings returns the correct amount of coins earned and \
            earnings are successfully added to balance"
         >:: fun _ ->
           TargetGame.reset_game ();
           simulate_game ();
           TargetGame.remove_dead_targets ();
           assert_equal ~printer:string_of_int 3
             (TargetGame.calculate_earnings ());
           Inventory.reset_balance ();
           TargetGame.reset_game () );
       ]

let memory_game_tests =
  "Test Suite Memory Game"
  >::: [
         ( "Initializes a 4 by 4 grid where the card should be different \
            majority of the time"
         >:: fun _ ->
           let state1 = MemoryGame.init () in
           let state2 = MemoryGame.init () in

           (* Grid is 4 by 4 *)
           for r = 0 to MemoryGame.size_of_grid - 1 do
             for c = 0 to MemoryGame.size_of_grid - 1 do
               ignore (MemoryGame.get_card r c state1)
             done
           done;
           (* Two inits should differ most of the time (random shuffle) *)
           let same = ref true in
           for i = 0 to 3 do
             for j = 0 to 3 do
               if
                 (MemoryGame.get_card i j state1).value
                 <> (MemoryGame.get_card i j state2).value
               then same := false
             done
           done;
           assert_bool "init should shuffle deck" (not !same) );
         ( "When a game first starts, determine_win should return false since \
            none of the cards are matched yet."
         >:: fun _ ->
           let state1 = MemoryGame.init () in

           assert_equal ~printer:string_of_bool
             (MemoryGame.determine_win state1)
             false );
         ( "The number of attempts in the beginning of the game should start \
            at  and should be 0 after reseting the game too"
         >:: fun _ ->
           assert_equal ~printer:string_of_int (MemoryGame.get_attempts ()) 0;
           let reset_state = MemoryGame.reset () in

           assert_equal ~printer:string_of_bool
             (MemoryGame.determine_win reset_state)
             false;
           assert_equal ~printer:string_of_int (MemoryGame.get_attempts ()) 0 );
         ( "The number of coins gained from a game determines on the number of \
            attempts made"
         >:: fun _ ->
           MemoryGame.attempts := 8;
           assert_equal ~printer:string_of_int 30
             (MemoryGame.determine_coins ());
           MemoryGame.attempts := 10;
           assert_equal ~printer:string_of_int 15
             (MemoryGame.determine_coins ());
           MemoryGame.attempts := 14;
           assert_equal ~printer:string_of_int 10
             (MemoryGame.determine_coins ());
           MemoryGame.attempts := 20;
           assert_equal ~printer:string_of_int 5 (MemoryGame.determine_coins ());
           MemoryGame.attempts := 40;
           assert_equal ~printer:string_of_int 2 (MemoryGame.determine_coins ())
         );
         ( "Testing flipping and hiding the card" >:: fun _ ->
           let state = MemoryGame.init () in
           let state1, _ = MemoryGame.flip (0, 0) state in
           let state2 = MemoryGame.hide state1 in
           assert_bool "card should be hidden"
             (not (MemoryGame.get_card 0 0 state2).flipped);
           let state = MemoryGame.init () in
           assert_bool "should not win immediately"
             (not (MemoryGame.determine_win state));

           let st_ref = ref state in
           for r = 0 to 3 do
             for c = 0 to 3 do
               let value = (MemoryGame.get_card r c !st_ref).value in
               for r2 = 0 to 3 do
                 for c2 = 0 to 3 do
                   if
                     (r, c) <> (r2, c2)
                     && (MemoryGame.get_card r2 c2 !st_ref).value = value
                   then
                     let s1, _ = MemoryGame.flip (r, c) !st_ref in
                     let s2, _ = MemoryGame.flip (r2, c2) s1 in
                     st_ref := s2
                 done
               done
             done
           done;

           assert_bool "win state should be true"
             (MemoryGame.determine_win !st_ref) );
       ]

let food_item_data =
  [ "food"; "Prickly Pie"; "10"; "10"; "5"; "0"; "prickly_pie.png" ]

let entertainment_item_data =
  [ "entertainment"; "Cactus Plushie"; "15"; "0"; "15"; "0"; "plushie.png" ]

let tool_item_data = [ "tool"; "Soap"; "8"; "0"; "0"; "15"; "soap.png" ]

let other_item_data =
  [ "unknown"; "Mystery Box"; "20"; "5"; "5"; "5"; "mystery.png" ]

(** Helper to create test items *)
let create_food_item () = init food_item_data

let create_entertainment_item () = init entertainment_item_data
let create_tool_item () = init tool_item_data
let create_other_item () = init other_item_data

(** Tests for init *)
let test_init_food_item _ =
  let item = create_food_item () in
  assert_equal ~printer:(fun s -> s) "Prickly Pie" (name item);
  assert_equal ~printer:string_of_int 10 (price item);
  assert_equal ~printer:string_of_int 10 (food_stat item);
  assert_equal ~printer:string_of_int 5 (happiness_stat item);
  assert_equal ~printer:string_of_int 0 (hygiene_stat item);
  assert_equal ~printer:(fun s -> s) "prickly_pie.png" (image item)

let test_init_entertainment_item _ =
  let item = create_entertainment_item () in
  assert_equal ~printer:(fun s -> s) "Cactus Plushie" (name item);
  assert_equal ~printer:string_of_int 15 (price item);
  assert_equal ~printer:string_of_int 0 (food_stat item);
  assert_equal ~printer:string_of_int 15 (happiness_stat item);
  assert_equal ~printer:string_of_int 0 (hygiene_stat item)

let test_init_tool_item _ =
  let item = create_tool_item () in
  assert_equal ~printer:(fun s -> s) "Soap" (name item);
  assert_equal ~printer:string_of_int 8 (price item);
  assert_equal ~printer:string_of_int 0 (food_stat item);
  assert_equal ~printer:string_of_int 0 (happiness_stat item);
  assert_equal ~printer:string_of_int 15 (hygiene_stat item)

let test_init_other_item _ =
  let item = create_other_item () in
  assert_equal ~printer:(fun s -> s) "Mystery Box" (name item);
  assert_equal ~printer:string_of_int 20 (price item);
  assert_equal ~printer:string_of_int 5 (food_stat item);
  assert_equal ~printer:string_of_int 5 (happiness_stat item);
  assert_equal ~printer:string_of_int 5 (hygiene_stat item)

(** Tests for accessor functions *)
let test_name _ =
  let item = create_food_item () in
  assert_equal ~printer:(fun s -> s) "Prickly Pie" (name item)

let test_price _ =
  let item = create_entertainment_item () in
  assert_equal ~printer:string_of_int 15 (price item)

let test_image _ =
  let item = create_tool_item () in
  assert_equal ~printer:(fun s -> s) "soap.png" (image item)

let test_food_stat _ =
  let item = create_food_item () in
  assert_equal ~printer:string_of_int 10 (food_stat item)

let test_happiness_stat _ =
  let item = create_entertainment_item () in
  assert_equal ~printer:string_of_int 15 (happiness_stat item)

let test_hygiene_stat _ =
  let item = create_tool_item () in
  assert_equal ~printer:string_of_int 15 (hygiene_stat item)

(** Tests for displayDetails *)
let test_display_details_food _ =
  let item = create_food_item () in
  let expected = [ "Prickly Pie"; "a food item"; "10"; "5"; "0" ] in
  assert_equal ~printer:string_list_printer expected (displayDetails item)

let test_display_details_entertainment _ =
  let item = create_entertainment_item () in
  let expected = [ "Cactus Plushie"; "a toy item"; "0"; "15"; "0" ] in
  assert_equal ~printer:string_list_printer expected (displayDetails item)

let test_display_details_tool _ =
  let item = create_tool_item () in
  let expected = [ "Soap"; "a cleaning item"; "0"; "0"; "15" ] in
  assert_equal ~printer:string_list_printer expected (displayDetails item)

let test_display_details_other _ =
  let item = create_other_item () in
  let expected = [ "Mystery Box"; ""; "5"; "5"; "5" ] in
  assert_equal ~printer:string_list_printer expected (displayDetails item)

(** Tests for edge cases *)
let test_zero_stats _ =
  let data = [ "food"; "Water"; "1"; "0"; "0"; "0"; "water.png" ] in
  let item = init data in
  assert_equal ~printer:string_of_int 0 (food_stat item);
  assert_equal ~printer:string_of_int 0 (happiness_stat item);
  assert_equal ~printer:string_of_int 0 (hygiene_stat item)

let test_high_price _ =
  let data =
    [ "entertainment"; "Luxury Toy"; "1000"; "0"; "50"; "0"; "luxury.png" ]
  in
  let item = init data in
  assert_equal ~printer:string_of_int 1000 (price item)

let test_all_stats_present _ =
  let data = [ "food"; "Super Item"; "50"; "20"; "20"; "20"; "super.png" ] in
  let item = init data in
  assert_equal ~printer:string_of_int 20 (food_stat item);
  assert_equal ~printer:string_of_int 20 (happiness_stat item);
  assert_equal ~printer:string_of_int 20 (hygiene_stat item)

(** Test suite **)
let item_tests =
  "Item Tests"
  >::: [
         "test_init_food_item" >:: test_init_food_item;
         "test_init_entertainment_item" >:: test_init_entertainment_item;
         "test_init_tool_item" >:: test_init_tool_item;
         "test_init_other_item" >:: test_init_other_item;
         "test_name" >:: test_name;
         "test_price" >:: test_price;
         "test_image" >:: test_image;
         "test_food_stat" >:: test_food_stat;
         "test_happiness_stat" >:: test_happiness_stat;
         "test_hygiene_stat" >:: test_hygiene_stat;
         "test_display_details_food" >:: test_display_details_food;
         "test_display_details_entertainment"
         >:: test_display_details_entertainment;
         "test_display_details_tool" >:: test_display_details_tool;
         "test_display_details_other" >:: test_display_details_other;
         "test_zero_stats" >:: test_zero_stats;
         "test_high_price" >:: test_high_price;
         "test_all_stats_present" >:: test_all_stats_present;
       ]

let item_data = [ "food"; "Berry"; "10"; "5"; "0"; "0"; "berry.png" ]
let create_item () = Item.init item_data

let setup _ =
  reset_balance ();
  (* clear inventory using public functions instead of accessing internal ref *)
  let rec clear_inventory () =
    match get_inventory () with
    | [] -> ()
    | _ ->
        let _ = use_item 0 in
        clear_inventory ()
  in
  clear_inventory ()

(** Earn tests *)
let test_earn _ =
  setup ();
  earn 50;
  assert_equal ~printer:string_of_int 50 (getBalance ());
  earn 20;
  assert_equal ~printer:string_of_int 70 (getBalance ())

(** Buy tests *)
let test_buy_success _ =
  setup ();
  earn 15;
  buy (create_item ());
  assert_equal ~printer:string_of_int 5 (getBalance ());
  assert_equal ~printer:string_of_int 1 (List.length (get_inventory ()))

let test_buy_failure _ =
  setup ();
  earn 5;
  assert_raises TooPoor (fun () -> buy (create_item ()));
  assert_equal ~printer:string_of_int 5 (getBalance ())

let test_buy_exact _ =
  setup ();
  earn 10;
  buy (create_item ());
  assert_equal ~printer:string_of_int 0 (getBalance ())

(** Store and use tests *)
let test_store _ =
  setup ();
  store_in_inventory (create_item ());
  store_in_inventory (create_item ());
  assert_equal ~printer:string_of_int 2 (List.length (get_inventory ()))

let test_use_item _ =
  setup ();
  let item = create_item () in
  store_in_inventory item;
  let used = use_item 0 in
  assert_equal ~printer:(fun s -> s) (Item.name item) (Item.name used);
  assert_equal ~printer:string_of_int 0 (List.length (get_inventory ()))

let test_use_empty _ =
  setup ();
  assert_raises EmptyInventory (fun () -> use_item 0)

let test_use_middle _ =
  setup ();
  store_in_inventory (create_item ());
  store_in_inventory (create_item ());
  store_in_inventory (create_item ());
  let _ = use_item 1 in
  assert_equal ~printer:string_of_int 2 (List.length (get_inventory ()))

(** Reset test *)
let test_reset _ =
  setup ();
  earn 100;
  store_in_inventory (create_item ());
  reset_balance ();
  assert_equal ~printer:string_of_int 0 (getBalance ());
  assert_equal ~printer:string_of_int 1 (List.length (get_inventory ()))

(** Workflow test *)
let test_workflow _ =
  setup ();
  earn 30;
  buy (create_item ());
  buy (create_item ());
  assert_equal ~printer:string_of_int 10 (getBalance ());
  assert_equal ~printer:string_of_int 2 (List.length (get_inventory ()));
  let _ = use_item 0 in
  assert_equal ~printer:string_of_int 1 (List.length (get_inventory ()))

let inventory_tests =
  "Inventory Tests"
  >::: [
         "earn" >:: test_earn;
         "buy_success" >:: test_buy_success;
         "buy_failure" >:: test_buy_failure;
         "buy_exact" >:: test_buy_exact;
         "store" >:: test_store;
         "use_item" >:: test_use_item;
         "use_empty" >:: test_use_empty;
         "use_middle" >:: test_use_middle;
         "reset" >:: test_reset;
         "workflow" >:: test_workflow;
       ]

let shop_tests =
  "Shop Tests"
  >::: [
         ( "Item_details return correspondings item's details" >:: fun _ ->
           Shop.init_shop "../data/storeItems.csv";
           let string_array_to_string array =
             List.fold_left (fun acc i -> acc ^ " " ^ i) "" array
           in
           let item_detail1 =
             Shop.get_item_details (Shop.get_shop_inventory ()).(1)
           in
           assert_equal ~printer:string_array_to_string
             [ "Saltbush salad"; "a food item"; "5"; "2"; "0" ]
             item_detail1;
           let item_detail2 =
             Shop.get_item_details (Shop.get_shop_inventory ()).(2)
           in
           assert_equal ~printer:string_array_to_string
             [ "Prickly pie"; "a food item"; "10"; "10"; "0" ]
             item_detail2 );
         ( "Purchase_item successfully added item to inventory and deducts \
            from balance"
         >:: fun _ ->
           let item_array_to_string array =
             List.fold_left (fun acc i -> acc ^ " " ^ Item.name i) "" array
           in
           Shop.init_shop "../data/storeItems.csv";
           Inventory.reset_balance ();
           Inventory.clear_inventory ();
           Inventory.earn 100;
           (*Inventory is empty before purchase and balance is unchanged*)
           assert_equal ~printer:item_array_to_string []
             (Inventory.get_inventory ());
           assert_equal ~printer:string_of_int 100 (Inventory.getBalance ());
           Shop.purchase_item (Shop.get_shop_inventory ()).(1);
           (*Inventory contains item purchased and balance is deducted
             accordingly*)
           assert_equal ~printer:item_array_to_string
             [ (Shop.get_shop_inventory ()).(1) ]
             (Inventory.get_inventory ());
           assert_equal ~printer:string_of_int 92 (Inventory.getBalance ());
           (*Inventory contains item purchased and balance is deducted
             accordingly*)
           Shop.purchase_item (Shop.get_shop_inventory ()).(2);
           assert_equal ~printer:item_array_to_string
             [
               (Shop.get_shop_inventory ()).(2);
               (Shop.get_shop_inventory ()).(1);
             ]
             (Inventory.get_inventory ());
           assert_equal ~printer:string_of_int 74 (Inventory.getBalance ()) );
       ]

let tests =
  "test suite"
  >::: [
         camel_game_test;
         number_game_test;
         target_game_test;
         item_tests;
         inventory_tests;
         memory_game_tests;
         shop_tests;
       ]

let _ = run_test_tt_main tests
