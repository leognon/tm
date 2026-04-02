open! Core

let printTape show t =
  print_string "T: ";
  t |> show |> print_endline
;;
