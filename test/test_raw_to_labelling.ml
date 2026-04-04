open! Core
open Lib

module Inc = struct
  module Gamma = Constructions.Binary
  module Ast = Ast.Make (Gamma)
  module Labelling = Labelling.Make (Gamma)
  open Constructions

  let increment_program : Ast.Raw.program =
    [ Label "loop"
    ; Match
        [ { head = [ Binary.Dollar; Binary.One ]; instrs = [ Move Tm.Right; Jmp "loop" ] }
        ; { head = [ Binary.Zero; Binary.Blank ]
          ; instrs = [ Write Binary.One; Jmp "reset" ]
          }
        ]
    ; Label "reset"
    ; Match [ { head = [ Binary.Dollar ]; instrs = [ Return ] } ]
    ; Move Tm.Left
    ; Jmp "reset"
    ]
  ;;

  let%expect_test "labelling: increment program" =
    let labelled = Labelling.program_of_raw increment_program in
    print_s (Ast.Labelled.sexp_of_program labelled);
    [%expect
      {|
      (((label (Guid 0))
        (instr
         (Match
          (((head (Dollar One))
            (instrs
             (((label (Guid 1)) (instr (Move Right)))
              ((label (Guid 2)) (instr (Jmp (Guid 0)))))))
           ((head (Zero Blank))
            (instrs
             (((label (Guid 3)) (instr (Write One)))
              ((label (Guid 4)) (instr (Jmp (Guid 5)))))))))))
       ((label (Guid 5))
        (instr
         (Match (((head (Dollar)) (instrs (((label (Guid 6)) (instr Return)))))))))
       ((label (Guid 7)) (instr (Move Left)))
       ((label (Guid 8)) (instr (Jmp (Guid 5)))))
      |}]
  ;;

  let%expect_test "labelling: edge 1 - several preceeding labels" =
    [ Label "pre_a"; Label "pre_b"; Move Tm.Right; Jmp "pre_a"; Jmp "pre_b" ]
    |> Labelling.program_of_raw
    |> Ast.Labelled.sexp_of_program
    |> print_s;
    [%expect
      {|
      (((label (Guid 0)) (instr (Move Right)))
       ((label (Guid 1)) (instr (Jmp (Guid 0))))
       ((label (Guid 2)) (instr (Jmp (Guid 0)))))
      |}]
  ;;

  let%expect_test "labelling: edge 2 - empty match" =
    [ Match [] ] |> Labelling.program_of_raw |> Ast.Labelled.sexp_of_program |> print_s;
    [%expect {|(((label (Guid 0)) (instr (Match ()))))|}]
  ;;

  let%expect_test "labelling: edge 3 - labels referenced in inner/instrs" =
    [ Match
        [ { head = [ Binary.Zero ]; instrs = [ Label "only_in_c1" ] }
        ; { head = [ Binary.One ]; instrs = [ Label "only_in_c2"; Move Tm.Right ] }
        ]
    ; Write Binary.One
    ; Jmp "only_in_c1"
    ; Jmp "only_in_c2"
    ]
    |> Labelling.program_of_raw
    |> Ast.Labelled.sexp_of_program
    |> print_s;
    [%expect
      {|
      (((label (Guid 0))
        (instr
         (Match
          (((head (Zero)) (instrs ()))
           ((head (One)) (instrs (((label (Guid 1)) (instr (Move Right))))))))))
       ((label (Guid 2)) (instr (Write One)))
       ((label (Guid 3)) (instr (Jmp (Guid 2))))
       ((label (Guid 4)) (instr (Jmp (Guid 1)))))
      |}]
  ;;

  let%expect_test "labelling: edge 4 - only labels, nothing emitted" =
    [ Label "g1"; Label "g2" ]
    |> Labelling.program_of_raw
    |> Ast.Labelled.sexp_of_program
    |> print_s;
    [%expect {|()|}]
  ;;

  let%expect_test "labelling: duplicate label in one batch" =
    (try
       ignore
         (Labelling.program_of_raw [ Label "x"; Label "x"; Move Tm.Right ]
          : Ast.Labelled.program)
     with
     | Failure m -> print_endline m);
    [%expect {| Duplicate label |}]
  ;;

  let%expect_test "labelling: unknown jump target" =
    (try ignore (Labelling.program_of_raw [ Jmp "nope" ] : Ast.Labelled.program) with
     | Failure m -> print_endline m);
    [%expect {| Unknown label nope |}]
  ;;
end
