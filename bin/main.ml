open Raylib
(* open CS3110_Final_Project *)

let () =
  init_window 800 450 "Game Menu";
  set_target_fps 60;

  let playing_number_game = ref false in

  while not (window_should_close ()) do
    begin_drawing ();
    clear_background Color.raywhite;

    if not !playing_number_game then begin
      draw_text "Press N to play the Number Game" 200 200 20 Color.black;

      if is_key_pressed Key.N then playing_number_game := true
    end
    else begin draw_text "Number Game running..." 250 200 20 Color.darkgreen
      (* Call your NumberGame logic here *)
    end;

    end_drawing ()
  done;

  close_window ()
