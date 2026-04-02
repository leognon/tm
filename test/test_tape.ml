open! Core
open Helpers
open Lib.Constructions

let%expect_test _ =
  let module Tape = Lib.Tape.Make (Binary) in
  let printTape ?(showBlanks = false) = printTape (Tape.to_string ~showBlanks) in
  let tape = Tape.makeTape "" in
  printTape tape;
  Tape.write tape 3 Binary.Zero;
  printTape tape;
  printTape ~showBlanks:true tape;
  Tape.write tape 3 Binary.Blank;
  printTape tape;
  printTape ~showBlanks:true tape;
  [%expect
    {|
    T:
    T: ___0
    T: ___0
    T:
    T: ____
    |}]
;;

let%expect_test _ =
  let module Tape = Lib.Tape.Make (Chars) in
  let printTape ?(showBlanks = false) = printTape (Tape.to_string ~showBlanks) in
  let tape = Tape.makeTape "" in
  printTape tape;
  Tape.write tape 0 'a';
  printTape tape;
  Tape.write tape 2 'b';
  printTape tape;
  String.init 6 ~f:(fun i -> Tape.read tape i) |> print_endline;
  Tape.write tape 15 'c';
  printTape tape;
  Tape.write tape 30 'c';
  printTape tape;
  [%expect
    {|
    T:
    T: a
    T: a_b
    a_b___
    T: a_b____________c
    T: a_b____________c______________c
    |}]
;;
