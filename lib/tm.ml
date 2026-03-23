type dir =
  | Left
  | Right

module Make
    (Q : sig
       type t

       val show : t -> string
     end)
    (Gamma : Tape.Gamma) =
struct
  module StringSet = Set.Make (String)
  module Tape = Tape.Make (Gamma)

  type q = Q.t
  type action = q * Gamma.t * dir

  type t =
    { q0 : q
    ; stopStates : q list
    ; delta : q -> Gamma.t -> action
    }

  type config =
    { mutable q : q
    ; mutable head : int
    ; tape : Tape.t
    }

  let initConfig q0 inp = { q = q0; head = 0; tape = Tape.makeTape inp }

  let printConfig c =
    print_endline @@ Tape.to_string c.tape;
    print_string @@ String.make c.head ' ';
    print_string @@ "^ Q: " ^ Q.show c.q ^ "\n"
  ;;

  (** Advances a config one step. Returns true if machine should keep running, false to stop *)
  let stepConfig tm config =
    let q', c, dir = tm.delta config.q (Tape.read config.tape config.head) in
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
    not @@ List.mem q' tm.stopStates
  ;;

  let run ?(debug = false) tm inp =
    let cfg = initConfig tm.q0 inp in
    if debug then printConfig cfg;
    while stepConfig tm cfg do
      if debug then printConfig cfg
    done;
    cfg.tape
  ;;
end
