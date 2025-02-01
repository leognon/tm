type dir =
  | Left
  | Right

module Tape : sig
  type t

  val makeTape : string -> t
  val write : t -> int -> char -> unit
  val read : t -> int -> char
  val to_string : ?showBlanks:bool -> t -> string
end = struct
  type t = char Array.t ref

  let makeTape s = ref @@ Array.init (String.length s) (fun i -> s.[i])

  let write tape pos c =
    if pos < Array.length !tape
    then !tape.(pos) <- c
    else (
      let newTape =
        Array.init (pos + 1) (fun i ->
          if i < Array.length !tape then !tape.(i) else if i == pos then c else '_')
      in
      tape := newTape)
  ;;

  let read tape pos = if pos < Array.length !tape then !tape.(pos) else '_'

  let to_string ?(showBlanks = false) tape =
    let lastBlank = ref @@ (Array.length tape.contents - 1) in
    if not showBlanks
    then
      while !lastBlank >= 0 && tape.contents.(!lastBlank) == '_' do
        lastBlank := !lastBlank - 1
      done;
    String.init (max (!lastBlank + 1) 0) (fun i -> !tape.(i))
  ;;
end

module Make (Q : sig
    type t

    val show : t -> string
  end) =
struct
  module StringSet = Set.Make (String)

  type q = Q.t
  type action = q * char * dir

  type t =
    { q0 : q
    ; stopStates : q list
    ; delta : q -> char -> action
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
    <- (config.head
        +
        match dir with
        | Left -> -1
        | Right -> 1);
    if config.head < 0 then raise (failwith "Error. TM Moved head off tape");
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
