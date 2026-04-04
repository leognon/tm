open! Core

module Make (Gamma : Tape.Gamma) = struct
  module Ast = Ast.Make (Gamma)
  open Ast

  let rec edges_between (a : label Labelled.instr) (b : label Labelled.instr)
    : Graph.program * [ `Exited | `Not_exited ]
    =
    match a.instr with
    | Labelled.Match a' ->
      let edges =
        List.concat_map a' ~f:(fun clause ->
          let a_to_clause : Graph.edge =
            { state = a.label
            ; head = clause.head
            ; transition =
                Some
                  (List.hd_exn clause.instrs)
                    .label (* TODO: Assert or prune empty clauses *)
            ; write = None
            ; move = None
            }
          in
          let inner_edges, exited = get_edges clause.instrs in
          let clause_to_b =
            match exited with
            | `Exited -> []
            | `Not_exited ->
              let e : Graph.edge =
                { state =
                    (List.last_exn clause.instrs)
                      .label (* TODO: Assert or prune empty clauses *)
                ; head = Gamma.all
                ; transition = Some b.label
                ; write = None
                ; move = None
                }
              in
              [ e ]
          in
          (a_to_clause :: inner_edges) @ clause_to_b)
      in
      edges, `Not_exited
    | Labelled.Write w ->
      let edge : Graph.edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = Some b.label
        ; write = Some w
        ; move = None
        }
      in
      [ edge ], `Not_exited
    | Labelled.Move dir ->
      let edge : Graph.edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = Some b.label
        ; write = None
        ; move = Some dir
        }
      in
      [ edge ], `Not_exited
    | Labelled.Jmp lbl ->
      let edge : Graph.edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = Some lbl
        ; write = None
        ; move = None
        }
      in
      [ edge ], `Exited
    | Labelled.Return ->
      let edge : Graph.edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = None
        ; write = None
        ; move = None
        }
      in
      [ edge ], `Exited

  and get_edges (p : Labelled.program) : Graph.program * [ `Exited | `Not_exited ] =
    match p with
    | [] -> [], `Exited
    | [ x ] ->
      let exited =
        match x.instr with
        | Labelled.Jmp _ | Labelled.Return -> `Exited
        | _ -> `Not_exited
      in
      [], exited
    | a :: b :: rest ->
      let edges, exited = edges_between a b in
      let remaining_program =
        match exited with
        | `Exited -> rest
        | `Not_exited -> b :: rest
      in
      let rest_edges, exited' = get_edges remaining_program in
      edges @ rest_edges, exited'
  ;;
end
