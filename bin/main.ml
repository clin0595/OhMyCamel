let () = print_endline "Hello, World!"

open Raylib

let () =
  init_window 800 450 "Hello Raylib from OCaml!";
  set_target_fps 60;

  while not (window_should_close ()) do
    begin_drawing ();
    clear_background Color.raywhite;
    draw_text "It works!" 300 200 20 Color.black;
    end_drawing ()
  done;

  close_window ()
