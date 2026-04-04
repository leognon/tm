open! Core

module Make (Gamma : Tape.Gamma) = struct
  module Ast = Ast.Make (Gamma)
  open Ast

  type partial_jmp =
    [ `Label of label
    | `Unresolved of string
    ]

  type labeller_state =
    { label_map : label String.Map.t
    ; guid : int
    ; pending_labels : string list
    }

  type 'a labeller = ('a, labeller_state) State.t

  let push_pending s : unit labeller =
    fun state -> (), { state with pending_labels = s :: state.pending_labels }
  ;;

  (** Assigns all pending labels to a fresh guid and returns that guid *)
  let assign_pending : label labeller =
    fun state ->
    let g = Guid state.guid in
    let new_map =
      List.fold state.pending_labels ~init:state.label_map ~f:(fun acc label ->
        match Map.add ~key:label ~data:g acc with
        | `Ok v -> v
        | `Duplicate -> failwith "Duplicate label")
    in
    g, { label_map = new_map; guid = state.guid + 1; pending_labels = [] }
  ;;

  (* First add int labels and build label_map *)
  let rec label_instrs (instrs : Raw.raw_instr list)
    : partial_jmp Labelled.instr list labeller
    =
    let label_instr (raw_instr : Raw.raw_instr) =
      let open State.Let_syntax in
      match raw_instr with
      | Label s ->
        let%map () = push_pending s in
        None
      | Match clauses ->
        let%bind guid = assign_pending in
        let%bind clauses', final_pending =
          State.fold clauses ~init:([], []) ~f:(fun (acc, final_pending) clause ->
            let%bind instrs = label_instrs clause.instrs in
            let clause = { head = clause.head; instrs } in
            fun state ->
              ( (clause :: acc, List.concat [ state.pending_labels; final_pending ])
              , { state with pending_labels = [] } ))
        in
        let%map () =
          fun state ->
          (), { state with pending_labels = final_pending @ state.pending_labels }
        in
        { Labelled.label = guid; instr = clauses' |> List.rev |> Labelled.Match } |> Some
      | Write w ->
        let%map guid = assign_pending in
        { Labelled.label = guid; instr = Labelled.Write w } |> Some
      | Move dir ->
        let%map guid = assign_pending in
        { Labelled.label = guid; instr = Labelled.Move dir } |> Some
      | Return ->
        let%map guid = assign_pending in
        { Labelled.label = guid; instr = Labelled.Return } |> Some
      | Jmp l ->
        let%map guid = assign_pending in
        { Labelled.label = guid; instr = Labelled.Jmp (`Unresolved l) } |> Some
    in
    State.fold instrs ~init:[] ~f:(fun acc instr ->
      let open State.Let_syntax in
      let%map labelled_instr = label_instr instr in
      match labelled_instr with
      | None -> acc
      | Some v -> v :: acc)
    |> State.map ~f:List.rev
  ;;

  let rec resolve_labels
            (label_map : label String.Map.t)
            (end_labels : string list)
            (unresolved : partial_jmp Labelled.instr list)
    =
    let resolve_jmp = function
      | `Label l -> Labelled.Jmp l
      | `Unresolved s ->
        (match Map.find label_map s with
         | Some l -> Labelled.Jmp l
         | None ->
           (match List.find end_labels ~f:(String.equal s) with
            | None -> failwith ("Unknown label " ^ s)
            | Some _ ->
              (* A jump to a label that is at the end of the program is equivalent to a return *)
              Labelled.Return))
    in
    let rec resolve_label (instr : partial_jmp Labelled.instr) : label Labelled.instr =
      let resolved_instr =
        match instr.instr with
        | Labelled.Jmp l -> resolve_jmp l
        | Labelled.Match clauses ->
          Labelled.Match
            (List.map clauses ~f:(fun clause ->
               { clause with instrs = resolve_labels label_map end_labels clause.instrs }))
        | (Labelled.Move _ | Labelled.Write _ | Labelled.Return) as x -> x
      in
      { Labelled.label = instr.label; instr = resolved_instr }
    in
    List.map unresolved ~f:resolve_label
  ;;

  let program_of_raw (raw_program : Raw.program) : Labelled.program =
    let init_state = { pending_labels = []; label_map = String.Map.empty; guid = 0 } in
    let labelled, final_state = label_instrs raw_program init_state in
    resolve_labels final_state.label_map final_state.pending_labels labelled
  ;;
end
