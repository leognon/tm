open! Core

type dir =
  | Left
  | Right
[@@deriving show { with_path = false }, sexp_of]

(** Finite set of states *)
module type States = sig
  type t [@@deriving show, equal]

  val all : t list
end

(* Description of a TM *)
module type Tm = sig
  module Q : States

  (* TODO: Also make distinction between Sigma (input alphabet) and Gamma (tape alphabet) *)
  module Gamma : Tape.Gamma

  val q0 : Q.t
  val stopStates : Q.t list

  (* TODO: Make typesafe way to check that delta is valid, i.e. never outputs a Q.t that is not in Q.all
   or outputs a blank *)
  val delta : Q.t -> Gamma.t -> Q.t * Gamma.t * dir
end

(** Construct a TM that can be run on some initial tape *)
module Construct (Tm : Tm) : sig
  module Tape : Tape.Tape with type gamma := Tm.Gamma.t

  val run : ?debug:bool -> Tape.t -> Tape.t
end = struct
  module Q = Tm.Q
  module Gamma = Tm.Gamma
  module Tape = Tape.Make (Gamma)

  type q = Q.t

  type config =
    { mutable q : q
    ; mutable head : int
    ; tape : Tape.t
    }

  let initConfig inp = { q = Tm.q0; head = 0; tape = inp }

  let printConfig c =
    print_endline @@ Tape.to_string c.tape;
    print_string @@ String.make c.head ' ';
    print_string @@ "^ Q: " ^ Q.show c.q ^ "\n"
  ;;

  (** Advances a config one step. Returns true if machine should keep running, false to stop *)
  let stepConfig config =
    let q', c, dir = Tm.delta config.q (Tape.read config.tape config.head) in
    Tape.write config.tape config.head c;
    config.head
    <- max
         (config.head
          +
          match dir with
          | Left -> -1
          | Right -> 1)
         0;
    config.q <- q';
    not @@ List.mem Tm.stopStates q' ~equal:Q.equal
  ;;

  let run ?(debug = false) inp =
    let cfg = initConfig inp in
    if debug then printConfig cfg;
    while stepConfig cfg do
      if debug then printConfig cfg
    done;
    cfg.tape
  ;;
end
