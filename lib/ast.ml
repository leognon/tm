open! Core

module Make (Gamma : Tape.Gamma) = struct
  type 'a match_clause =
    { head : Gamma.t list (* Head can match any in this list *)
    ; instrs : 'a list
    }

  type raw_instr =
    | Write of Gamma.t
    | Move of Tm.dir
    | Match of raw_instr match_clause list
    | Label of string
    | Jmp of string
    | Return

  type raw_program = raw_instr list
  type label = Guid of int

  type 'label instr' =
    | Write of Gamma.t
    | Move of Tm.dir
    | Match of 'label instr match_clause list
    | Jmp of 'label
    | Return

  and 'label instr =
    { label : label
    ; instr : 'label instr'
    }

  type program = label instr list

  type labeller_state =
    { label_map : label String.Map.t
    ; guid : int (* The guid that will be assigned to the next instr *)
    ; pending_labels : string list
    }

  type 'a labeller = ('a, labeller_state) State.t

  let push_pending s : unit labeller =
    fun state -> (), { state with pending_labels = s :: state.pending_labels }
  ;;

  (** Assigns all pending labels to a fresh guid and returns that guid *)
  let assign_pending : label labeller =
    fun state ->
    let new_map =
      List.fold state.pending_labels ~init:state.label_map ~f:(fun acc label ->
        match Map.add ~key:label ~data:(Guid state.guid) acc with
        | `Ok v -> v
        | `Duplicate -> failwith "Duplicate label")
    in
    Guid state.guid, { label_map = new_map; guid = state.guid + 1; pending_labels = [] }
  ;;

  let get_label (label : string) : label option labeller =
    fun state -> Map.find state.label_map label, state
  ;;

  (* First add int labels and build label_map *)
  let rec label_instrs (instrs : raw_instr list)
    : [ `Label of label | `Unresolved of string ] instr list labeller
    =
    let label_instr (raw_instr : raw_instr) =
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
            let clause = { clause with instrs } in
            fun state ->
              ( (clause :: acc, List.concat [ state.pending_labels; final_pending ])
              , { state with pending_labels = [] } ))
        in
        let%map () =
          fun state ->
          (), { state with pending_labels = final_pending @ state.pending_labels }
        in
        { label = guid; instr = clauses' |> List.rev |> Match } |> Some
      | Write w ->
        let%map guid = assign_pending in
        { label = guid; instr = Write w } |> Some
      | Move dir ->
        let%map guid = assign_pending in
        { label = guid; instr = Move dir } |> Some
      | Return ->
        let%map guid = assign_pending in
        { label = guid; instr = Return } |> Some
      | Jmp l ->
        let%map guid = assign_pending in
        { label = guid; instr = Jmp (`Unresolved l) } |> Some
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
            (unresolved : [ `Label of label | `Unresolved of string ] instr list)
    =
    let resolve_jmp = function
      | `Label l -> Jmp l
      | `Unresolved s ->
        (match Map.find label_map s with
         | Some l -> Jmp l
         | None ->
           (match List.find end_labels ~f:(String.equal s) with
            | None -> failwith ("Unknown label " ^ s)
            | Some l ->
              (* A jump to a label that is at the end of the program is equivalent to a return *)
              Return))
    in
    let rec resolve_label (instr : [ `Label of label | `Unresolved of string ] instr)
      : label instr
      =
      let resolved_instr =
        match instr.instr with
        | Jmp l -> resolve_jmp l
        | Match clauses ->
          Match
            (List.map clauses ~f:(fun clause ->
               { clause with instrs = resolve_labels label_map end_labels clause.instrs }))
        | (Move _ | Write _ | Return) as x -> x
      in
      { label = instr.label; instr = resolved_instr }
    in
    List.map unresolved ~f:resolve_label
  ;;

  let label_program (raw_program : raw_program) : program =
    let init_state = { pending_labels = []; label_map = String.Map.empty; guid = 0 } in
    let labelled, final_state = label_instrs raw_program init_state in
    resolve_labels final_state.label_map final_state.pending_labels labelled
  ;;

  type edge =
    { state : label
    ; head : Gamma.t list
    ; transition : label option (** None represents stop state *)
    ; write : Gamma.t option (** None represents writing the same character as head *)
    ; move : Tm.dir option (** None represents no move *)
    }

  let rec edges_between (a : label instr) (b : label instr)
    : edge list * [ `Exited | `Not_exited ]
    =
    match a.instr with
    | Match a' ->
      let edges =
        List.concat_map a' ~f:(fun clause ->
          let a_to_clause =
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
              [ { state =
                    (List.last_exn clause.instrs)
                      .label (* TODO: Assert or prune empty clauses *)
                ; head = Gamma.all
                ; transition = Some b.label
                ; write = None
                ; move = None
                }
              ]
          in
          (a_to_clause :: inner_edges) @ clause_to_b)
      in
      edges, `Not_exited
    | Write w ->
      let edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = Some b.label
        ; write = Some w
        ; move = None
        }
      in
      [ edge ], `Not_exited
    | Move dir ->
      let edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = Some b.label
        ; write = None
        ; move = Some dir
        }
      in
      [ edge ], `Not_exited
    | Jmp lbl ->
      let edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = Some lbl
        ; write = None
        ; move = None
        }
      in
      [ edge ], `Exited
    | Return ->
      let edge =
        { state = a.label
        ; head = Gamma.all
        ; transition = None
        ; write = None
        ; move = None
        }
      in
      [ edge ], `Exited

  and get_edges (p : program) : edge list * [ `Exited | `Not_exited ] =
    match p with
    | [] -> [], `Exited
    | [ x ] ->
      let exited =
        match x.instr with
        | Jmp _ | Return -> `Exited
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

  (*
    (module struct
      module Q = struct
        type t = int [@@deriving show, equal]

        let all = [ 0; 1 ]
      end

      module Gamma = Gamma

      let q0 = 0
      let stopStates = [ 1 ]
      let delta q head = min (q + 1) 1, Gamma.blank, (Right : Tm.dir)
    end)
  ;;
  *)
end
