open Lib.Tm

let printTape ?(showBlanks = false) t =
  print_string "T: ";
  t |> Tape.to_string ~showBlanks |> print_endline
;;

let%expect_test _ =
  let tape = Tape.makeTape "" in
  printTape tape;
  Tape.write tape 3 'a';
  printTape tape;
  printTape ~showBlanks:true tape;
  Tape.write tape 3 '_';
  printTape tape;
  printTape ~showBlanks:true tape;
  [%expect
    {|
    T:
    T: ___a
    T: ___a
    T:
    T: ____
    |}]
;;

let%expect_test _ =
  let tape = Tape.makeTape "" in
  printTape tape;
  Tape.write tape 0 'a';
  printTape tape;
  Tape.write tape 2 'b';
  printTape tape;
  Tape.read tape 0 |> print_char;
  Tape.read tape 1 |> print_char;
  Tape.read tape 2 |> print_char;
  Tape.read tape 3 |> print_char;
  Tape.read tape 4 |> print_char;
  Tape.read tape 5 |> print_char;
  print_newline ();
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

(* This TM changes every other character to a 0 *)
module StringTM = Make (struct
    type t = string

    let show = Fun.id
  end)

let writeZeros : StringTM.t =
  { q0 = "0"
  ; stopStates = [ "stop" ]
  ; delta =
      (fun q c ->
        if c == '_'
        then "stop", c, Right
        else (
          match q with
          | "0" -> "skip", '0', Right
          | "skip" -> "0", c, Right
          | _ -> raise (Invalid_argument ("Unknown state " ^ q))))
  }
;;

let%expect_test _ =
  let output = StringTM.run writeZeros "abcdef" in
  printTape output;
  [%expect {| T: 0b0d0f |}]
;;

(* Given an input with a binary number, increments it by 1 *)

(*
   Shift right:
  Mem contains last char seen (initially none)
  Write last char seen
  Move right
  If read blank, go to inc (carry = 1)
  else Go to shift right


Inc:
  Mem contains carry (1 or 0)
  If carry = 0, stop
  If carry = 1,
    If read 0, write 1 and stop
    If read 1, write 0 and go left
*)

(*
proc shiftRight(prevChar) {
  if (readHead == '_') {

  } else {
    write prevChar
    move right
    call shiftRight(readHead)
  }

}


proc main {
  shiftRight('$')
}
*)

module IncTM = struct
  module V1 = struct
    type state =
      | ShiftRight of char
      | Inc
      | GoRight
      | ShiftLeft of char
      | Stop
    [@@deriving show { with_path = false }]

    let incrementDelta q (c : char) =
      match q, c with
      | ShiftRight '_', '_' -> GoRight, '0', Right
      | ShiftRight '0', '_' -> GoRight, '1', Left
      | ShiftRight '1', '_' -> Inc, '0', Left
      | ShiftRight x, c -> ShiftRight c, x, Right
      | Inc, '1' -> Inc, '0', Left
      | Inc, '0' -> GoRight, '1', Left
      | Inc, '$' -> Stop, '1', Right (* Move right so we dont go off the tape *)
      | GoRight, '_' -> ShiftLeft '_', '_', Left
      | GoRight, x -> GoRight, x, Right
      | ShiftLeft x, '$' -> Stop, x, Right
      | ShiftLeft x, c -> ShiftLeft c, x, Left
      | Inc, _ -> raise (failwith "Increment saw unexpected char")
      | Stop, _ -> raise (failwith "TM has stopped already")
    ;;

    module TM = Make (struct
        type t = state

        let show = show_state
      end)

    let increment : TM.t =
      { q0 = ShiftRight '$'; stopStates = [ Stop ]; delta = incrementDelta }
    ;;

    let%expect_test _ =
      let output = TM.run increment "101" in
      printTape output;
      [%expect {| T: 110 |}]
    ;;

    let%expect_test _ =
      let output = TM.run increment "111" in
      printTape output;
      [%expect {| T: 1000 |}]
    ;;

    let%expect_test _ =
      let output = TM.run increment "011" in
      printTape output;
      [%expect {| T: 100 |}]
    ;;

    let%expect_test _ =
      let output = TM.run increment "" in
      printTape output;
      [%expect {| T: 0 |}]
    ;;

    let%expect_test _ =
      let output = TM.run increment "11110" in
      printTape output;
      [%expect {| T: 11111 |}]
    ;;
  end

  module V2 = struct
    (* Represents numbers as starting with $ and with MSB to the right *)
    type state =
      | Loop
      | Reset
      | Stop
    [@@deriving show]

    let incrementDelta q (c : char) =
      match q, c with
      | Loop, '$' -> Loop, '$', Right
      | Loop, '1' -> Loop, '0', Right
      | Loop, '0' -> Reset, '1', Left
      | Loop, '_' -> Reset, '1', Left
      | Reset, '$' -> Stop, '$', Left
      | Reset, _ -> Reset, c, Left
      | Loop, _ -> raise (failwith "Unexpected loop char")
      | Stop, _ -> raise (failwith "In stop state")
    ;;

    module TM = Make (struct
        type t = state

        let show = show_state
      end)

    let increment : TM.t = { q0 = Loop; stopStates = [ Stop ]; delta = incrementDelta }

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
