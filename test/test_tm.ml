open! Core
open Lib
open Helpers

(* This TM changes every other character to a 0 *)
module WriteZeros = struct
  module Q = struct
    type t = string [@@deriving show, equal]

    let all = [ "0"; "skip"; "stop" ]
  end

  module Gamma = Constructions.Chars

  let q0 = "0"
  let stopStates = [ "stop" ]

  let delta =
    fun q c ->
    if Char.equal c Constructions.Chars.blank
    then "stop", c, Tm.Right
    else (
      match q with
      | "0" -> "skip", '0', Right
      | "skip" -> "0", c, Right
      | _ -> raise (Invalid_argument ("Unknown state " ^ q)))
  ;;
end

module RunWriteZeros = Lib.Tm.Construct (WriteZeros)

let%expect_test _ =
  let open RunWriteZeros in
  let output = run (Tape.makeTape "abcdef") in
  printTape Tape.to_string output;
  [%expect {| T: 0b0d0f |}]
;;

module Inc = struct
  (* Represents numbers as starting with $ and with MSB to the right *)
  module Q = struct
    type t =
      | Loop
      | Reset
      | Stop
    [@@deriving show, equal, enumerate]
  end

  module Gamma = Constructions.Binary

  let q0 = Q.Loop
  let stopStates = [ Q.Stop ]

  let delta q c =
    let open Constructions.Binary in
    match q, c with
    | Q.Loop, Dollar -> Q.Loop, Dollar, Tm.Right
    | Loop, One -> Loop, Zero, Right
    | Loop, Zero -> Reset, One, Left
    | Loop, Blank -> Reset, One, Left
    | Reset, Dollar -> Stop, Dollar, Left
    | Reset, _ -> Reset, c, Left
    | Loop, _ -> raise (failwith "Unexpected loop char")
    | Stop, _ -> raise (failwith "In stop state")
  ;;
end

module RunInc = Lib.Tm.Construct (Inc)

let test x =
  let open RunInc in
  let output = run (Tape.makeTape x) in
  printTape Tape.to_string output
;;

let%expect_test _ =
  test "$101";
  [%expect {| T: $011 |}]
;;

let%expect_test _ =
  test "$111";
  [%expect {| T: $0001 |}]
;;

let%expect_test _ =
  test "$011";
  [%expect {| T: $111 |}]
;;

let%expect_test _ =
  test "$";
  [%expect {| T: $1 |}]
;;

let%expect_test _ =
  test "$11110";
  [%expect {| T: $00001 |}]
;;

(*
-- C level IR --
func fibb(n) {
  int a = 0
  int b = 1
  int i = 0
  int tmp

  while (i < n) {
    // a = a + b
    // b = a - b
    tmp = a
    a = a + b
    b = tmp
    i++
  }

  output b
}


-- TM IR (local functions that reasons about tape, head, and state) --
Tape representation:
  Tape alphabet is {0, 1} * {_, •}
  Set of fixed global constants delimited by #
  $aaaaaaå#bbbb#ccc

inc(a) {
  State: carry {0, 1}
  go to a

  label loop:
  match head, carry {
    0, 0 -> move left
    0, 1 -> write 1 and move left, carry = 0
    1, 0 -> write 1 and move left
    1, 1 -> write 1 and move left
    #, 0 -> jmp done
    #, 1 -> 
  }

  label done:

}

add(a, b) { Does a += b
  state: carry {0, 1}, b_digit

  go to a
  mark
  go to b
  mark

  label loop:

  b_digit := head
  match b_digit {
    # -> {}
    0, 1 -> {
      unmark
      left
      mark
    }
  }

  go to a
  match head, b_digit, carry {
    0, 0|#, 0 -> write 0; carry := 0
    0, 0|#, 1 -> write 1; carry := 0
    0, 1, 0 -> write 1; carry := 0
    0, 1, 1 -> write 0; carry := 1
    1, 0|#, 0 -> write 1; carry := 0
    1, 0|#, 1 -> write 0; carry := 1
    1, 1, 0 -> write 0; carry := 1
    1, 1, 1 -> write 1; carry := 1
    #, 0, 0 -> shift_right(); write #; right; write 0; carry := 0
    #, 0, 1 -> shift_right(); write #; right; write 1; carry := 0
    #, 1, 0 -> shift_right(); write #; right; write 1; carry := 0
    #, 1, 1 -> shift_right(); write #; right; write 0; carry := 1

    #, #, 0 -> jmp done
    #, #, 1 -> shift_right(); write #; right; write 1; jmp done
  }
  unmark
  left
  mark

  go to b
  jmp loop

  label done:
  unmark
}


inc(a) {
  tape a

  label loop:
  match head {
    $|1 -> right; jmp loop
    0|'_' -> write 1; jmp reset
  }

  label reset:
  match head {
    $ -> return
    * -> left; jmp reset
  }
}

*)
