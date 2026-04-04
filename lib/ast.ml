open! Core

module Make (Gamma : Tape.Gamma) = struct
  type 'instr match_clause =
    { head : Gamma.t list (* Head can match any in this list *)
    ; instrs : 'instr list
    }
  [@@deriving sexp_of]

  module Raw = struct
    type raw_instr =
      | Write of Gamma.t
      | Move of Tm.dir
      | Match of raw_instr match_clause list
      | Label of string
      | Jmp of string
      | Return

    type program = raw_instr list
  end

  type label = Guid of int [@@deriving sexp_of]

  module Labelled = struct
    type 'jmp instr' =
      | Write of Gamma.t
      | Move of Tm.dir
      | Match of 'jmp instr match_clause list
      | Jmp of 'jmp
      | Return

    and 'jmp instr =
      { label : label
      ; instr : 'jmp instr'
      }
    [@@deriving sexp_of]

    type program = label instr list [@@deriving sexp_of]
  end

  (** Control-flow graph IR: transitions as labelled edges. *)
  module Graph = struct
    type edge =
      { state : label
      ; head : Gamma.t list
      ; transition : label option (** None represents stop state *)
      ; write : Gamma.t option (** None represents writing the same character as head *)
      ; move : Tm.dir option (** None represents no move *)
      }
    [@@deriving sexp_of]

    type program = edge list [@@deriving sexp_of]
  end
end
