open Lib.Tape
open Lib.Tm
open Lib.Constructions
open Helpers

module WipeEveryOther = struct
  (* This TM changes every other character to a 0 *)
  module StringTM =
    Make
      (struct
        type t = string

        let show = Fun.id
      end)
      (Chars)

  let writeZeros : StringTM.t =
    { q0 = "0"
    ; stopStates = [ "stop" ]
    ; delta =
        (fun q c ->
          if c == Chars.blank
          then "stop", c, Right
          else (
            match q with
            | "0" -> "skip", '0', Right
            | "skip" -> "0", c, Right
            | _ -> raise (Invalid_argument ("Unknown state " ^ q))))
    }
  ;;

  let printTape = printTape StringTM.Tape.to_string

  let%expect_test _ =
    let output = StringTM.run writeZeros "abcdef" in
    printTape output;
    [%expect {| T: 0b0d0f |}]
  ;;
end

module IncTM = struct
  (* Represents numbers as starting with $ and with MSB to the right *)
  type state =
    | Loop
    | Reset
    | Stop
  [@@deriving show]

  let incrementDelta q c =
    match q, c with
    | Loop, Binary.Dollar -> Loop, Binary.Dollar, Right
    | Loop, Binary.One -> Loop, Binary.Zero, Right
    | Loop, Binary.Zero -> Reset, Binary.One, Left
    | Loop, Binary.Blank -> Reset, Binary.One, Left
    | Reset, Binary.Dollar -> Stop, Binary.Dollar, Left
    | Reset, _ -> Reset, c, Left
    | Loop, _ -> raise (failwith "Unexpected loop char")
    | Stop, _ -> raise (failwith "In stop state")
  ;;

  module TM =
    Make
      (struct
        type t = state

        let show = show_state
      end)
      (Binary)

  let increment : TM.t = { q0 = Loop; stopStates = [ Stop ]; delta = incrementDelta }
  let printTape = printTape TM.Tape.to_string

  (*
  let module Tape = Lib.Tape.Make (Binary) in
  let printTape ?(showBlanks = false) = printTape (Tape.to_string ~showBlanks) in
  *)
  let%expect_test _ =
    let output = TM.run increment "$101" in
    printTape output;
    [%expect {| T: $011 |}]
  ;;

  let%expect_test _ =
    let output = TM.run increment "$111" in
    printTape output;
    [%expect {| T: $0001 |}]
  ;;

  let%expect_test _ =
    let output = TM.run increment "$011" in
    printTape output;
    [%expect {| T: $111 |}]
  ;;

  let%expect_test _ =
    let output = TM.run increment "$" in
    printTape output;
    [%expect {| T: $1 |}]
  ;;

  let%expect_test _ =
    let output = TM.run increment "$11110" in
    printTape output;
    [%expect {| T: $00001 |}]
  ;;
end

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



-- TM Desc --
...







# Idea: Simulate n tape TM by interleaving tapes
# To move right within a tape, move right n times
# Idea: Represent integers with MSB to the right (since tape extends infinitely to the right)

inc(a) {
  tape a

  label loop:
  match head {
    $ -> right; jmp loop
    0|'_' -> write 1; jmp reset_head
    1 -> right; jmp loop
  }

  label reset_head:
  match head {
    $ -> return
    * -> left; jmp done_inc
  }
}



Goal:
- Easily able to write small programs that compile to a TM (7-tuple)
- Play simple game on it? Tetris on a TM?

*)
