open Lib.Tm

let printTape t = t |> Tape.to_string |> print_endline


let%expect_test _ =
  let tape = Tape.makeTape "" in
  printTape tape;
  Tape.write tape 3 'a';
  printTape tape;
  [%expect {| ___a |}]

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
  [%expect {|
    a
    a_b
    a_b___
    a_b____________c
    a_b____________c______________c
    |}]


(* This TM changes every other character to a 0 *)
let writeZeros : TM.t =
  { q0 = "0"
  ; delta = (fun q c ->
      if c == '_' then Stop
      else
        (
        match q with
        | "0" -> Move ("skip", '0', Right)
        | "skip" -> Move ("0", c, Right)
        | _ -> raise (Invalid_argument ("Unknown state " ^ q))
        )
  )
  }


let%expect_test _ =
  let tape = TM.run writeZeros "abcdef" in
  printTape tape;
  [%expect {| 0b0d0f |}]
