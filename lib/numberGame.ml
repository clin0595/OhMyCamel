open Lwt_io

let main =
  let%lwt line = read_line stdin in
  printf "You entered: %s\n" line

let () = Lwt_main.run main
let number = Random.int 10
