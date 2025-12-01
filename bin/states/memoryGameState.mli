open Game_logic
(** Frame-based graphics for the Memory Match game. *)

val card_width : int
(** [card_width] is the width of each card in pixels. *)

val card_height : int
(** [card_height] is the height of each card in pixels. *)

val padding : int
(** [padding] is the space between cards in pixels. *)

val board_x : int
(** [board_x] is the x-coordinate of the top-left corner of the board. *)

val board_y : int
(** [board_y] is the y-coordinate of the top-left corner of the board. *)

val load_textures : unit -> unit
(** [load_textures ()] loads all card face textures and the back texture. *)

val unload_textures : unit -> unit
(** [unload_textures ()] unloads all textures from memory. *)

val run_frame : MemoryGame.t ref -> unit
(** [run_frame state] performs one frame of drawing and interaction for the
    memory game. Handles card flips, cooldowns, clicks, reset, and win logic. *)
