
type dir = Left | Right

type action = (dir * char * string)

module Tape : sig
  type t

  val makeTape : string -> t
  val write : t -> int -> char -> unit
  val read : t -> int -> char
  val to_string : t -> string
end = struct
  type t = char Array.t ref

  let makeTape s = ref @@ Array.init (String.length s) (fun i -> s.[i])

  let write tape pos c =
    if pos < Array.length !tape
    then (!tape).(pos) <- c
    else
      let newTape = Array.init (pos+1) (fun i ->
        if i < Array.length !tape then !tape.(i)
        else if i == pos then c
        else '_')
      in tape := newTape

    let read tape pos =
      if pos < Array.length !tape
      then !tape.(pos)
      else '_'

    let to_string tape = String.init (Array.length !tape) (fun i -> !tape.(i))
end


module TM = struct
  module StringSet = Set.Make (String)

  type action =
    | Move of (string * char * dir)
    | Stop

  type t =
    { delta : string -> char -> action
    ; q0 : string
    }

  type config =
    { mutable q : string
    ; mutable head : int
    ; tape : Tape.t
    }

  let initConfig q0 inp =
    { q = q0
    ; head = 0
    ; tape = Tape.makeTape inp
    }
  
  let stepConfig tm config =
      match tm.delta config.q (Tape.read config.tape config.head) with
      | Stop -> false
      | Move (q', c, dir) ->
          Tape.write config.tape config.head c;
          config.head <- config.head + (match dir with | Left -> -1 | Right -> 1);
          config.q <- q';
          true

  let run tm inp =
    let cfg = initConfig tm.q0 inp in
    while stepConfig tm cfg do
      ()
    done;
    cfg.tape
end
