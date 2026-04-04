open! Core

(* Tape alphabet *)
module type Gamma = sig
  type t [@@deriving sexp_of]

  val all : t list
  val blank : t
  val is_blank : t -> bool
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
    ref @@ Array.init (String.length s) ~f:(fun i -> s.[i] |> Gamma.of_char_exn)
  ;;

  let write tape pos c =
    if pos < Array.length !tape
    then !tape.(pos) <- c
    else (
      let newTape =
        Array.init (pos + 1) ~f:(fun i ->
          if i < Array.length !tape
          then !tape.(i)
          else if Int.equal i pos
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
      while !lastBlank >= 0 && Gamma.is_blank tape.contents.(!lastBlank) do
        lastBlank := !lastBlank - 1
      done;
    String.init (max (!lastBlank + 1) 0) ~f:(fun i -> !tape.(i) |> Gamma.show)
  ;;
end
