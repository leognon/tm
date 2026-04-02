open! Core
open Lib
open Helpers

let show_tm (module Tm : Tm.Tm) : string =
  let show_gamma w = Tm.Gamma.show w |> String.make 1 in
  let start = "q0: " ^ (Tm.q0 |> Tm.Q.show) in
  let stop =
    "Stop: {" ^ (Tm.stopStates |> List.map ~f:Tm.Q.show |> String.concat ~sep:", ") ^ "}"
  in
  let delta =
    List.cartesian_product Tm.Q.all Tm.Gamma.all
    |> List.map ~f:(fun (q, w) ->
      let args = Tm.Q.show q ^ ", " ^ show_gamma w in
      let q', w', dir = Tm.delta q w in
      let output = Tm.Q.show q' ^ ", " ^ show_gamma w' ^ ", " ^ Lib.Tm.show_dir dir in
      "∂(" ^ args ^ ") = " ^ output)
    |> String.concat ~sep:"\n"
  in
  [ start; stop; delta ] |> String.concat ~sep:"\n"
;;

module Inc = struct
  module Gamma = Constructions.Binary
  module Ast = Ast.Make (Gamma)

  (*
  let program = Ast.(Seq [ Write Constructions.Binary.Zero; Return ])

  let _ =
    let open Ast in
    let program =
      [ Label "loop"
      ; Label "duplicate"
      ; Match
          [ { head = [ Binary.Dollar; Binary.One ]; node = [ Move Right; Jmp "loop" ] }
          ; { head = [ Binary.Zero; Binary.Blank ]; node = [ Write 1; Jmp "reset" ] }
          ]
      ; Label "reset"
      ; Match [ { head = [ Binary.Dollar ]; node = Return } ]
      ; Move Left
      ; Jmp "reset"
      ]
    in
    let program =
      [ ( [ "loop" ]
        , Match
            [ { head = [ Binary.Dollar; Binary.One ]
              ; node = [ [ "loop0"; 0 ], Move Right; [ "loop0"; 1 ], Jmp "loop" ]
              }
            ; { head = [ Binary.Zero; Binary.Blank ]
              ; node = [ [ "loop1"; 0 ], Write 1; [ "loop1"; 1 ], Jmp "reset" ]
              }
            ] )
      ; [ "reset" ], Match [ { head = [ Binary.Dollar ]; node = [ "reset0" ], Return } ]
      ; [ 0 ], Move Left
      ; [ 1 ], Jmp "reset"
      ]
    in
    let edges = [ [ "loop" ], [ Binary.Dollar; Binary.One ], [ "loop0"; 0 ] ] in
    _
  ;;

  let tm = Ast.compile program

  let%expect_test "asdf" =
    show_tm tm |> print_endline;
    [%expect
      {|
      q0: 0
      Stop: {1}
      ∂(0, 0) = 1, _, Right
      ∂(0, 1) = 1, _, Right
      ∂(0, $) = 1, _, Right
      ∂(0, #) = 1, _, Right
      ∂(0, _) = 1, _, Right
      ∂(1, 0) = 1, _, Right
      ∂(1, 1) = 1, _, Right
      ∂(1, $) = 1, _, Right
      ∂(1, #) = 1, _, Right
      ∂(1, _) = 1, _, Right
      |}]
  ;;
  *)

  (*
  let q0 = Q.Loop
  let stopStates = [ Q.Stop ]

  let delta q c =
    match q, c with
    | Q.Loop, Binary.Dollar -> Q.Loop, Binary.Dollar, Right
    | Loop, Binary.One -> Loop, Binary.Zero, Right
    | Loop, Binary.Zero -> Reset, Binary.One, Left
    | Loop, Binary.Blank -> Reset, Binary.One, Left
    | Reset, Binary.Dollar -> Stop, Binary.Dollar, Left
    | Reset, _ -> Reset, c, Left
    | Loop, _ -> raise (failwith "Unexpected loop char")
    | Stop, _ -> raise (failwith "In stop state")
  ;;
  *)
end

(*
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

*)
