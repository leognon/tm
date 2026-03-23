(* Tape alphabet *)
module type Gamma = sig
  type t

  val blank : t
  val show : t -> char
  val of_char_exn : char -> t
end

module type Tape = sig
  type gamma
  type t

  val makeTape : string -> t
  val write : t -> int -> gamma -> unit
  val read : t -> int -> gamma
  val to_string : ?showBlanks:bool -> t -> string
end

module Make (Gamma : Gamma) : Tape with type gamma := Gamma.t = struct
  type t = Gamma.t Array.t ref

  let makeTape s =
    ref @@ Array.init (String.length s) (fun i -> s.[i] |> Gamma.of_char_exn)
  ;;

  let write tape pos c =
    if pos < Array.length !tape
    then !tape.(pos) <- c
    else (
      let newTape =
        Array.init (pos + 1) (fun i ->
          if i < Array.length !tape
          then !tape.(i)
          else if i == pos
          then c
          else Gamma.blank)
      in
      tape := newTape)
  ;;

  let read tape pos = if pos < Array.length !tape then !tape.(pos) else Gamma.blank

  let to_string ?(showBlanks = false) tape =
    let lastBlank = ref @@ (Array.length tape.contents - 1) in
    if not showBlanks
    then
      while !lastBlank >= 0 && tape.contents.(!lastBlank) == Gamma.blank do
        lastBlank := !lastBlank - 1
      done;
    String.init (max (!lastBlank + 1) 0) (fun i -> !tape.(i) |> Gamma.show)
  ;;
end
