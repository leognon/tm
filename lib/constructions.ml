open! Core

(* Standard tape alphabet with 0, 1, $, and # *)
module Binary = struct
  type t =
    | Zero
    | One
    | Dollar
    | Hash
    | Blank
  [@@deriving enumerate, sexp_of]

  let blank = Blank

  let is_blank = function
    | Blank -> true
    | _ -> false
  ;;

  let show = function
    | Zero -> '0'
    | One -> '1'
    | Dollar -> '$'
    | Hash -> '#'
    | Blank -> '_'
  ;;

  let of_char_exn : char -> t = function
    | '0' -> Zero
    | '1' -> One
    | '$' -> Dollar
    | '#' -> Hash
    | '_' -> Blank
    | _ -> failwith "Invalid tape symbol"
  ;;
end

module Chars = struct
  type t = char [@@deriving sexp_of]

  let all =
    List.init 26 ~f:(fun i -> Char.of_int_exn (i + Char.to_int 'a'))
    @ List.init 26 ~f:(fun i -> Char.of_int_exn (i + Char.to_int 'A'))
    @ List.init 10 ~f:(fun i -> Char.of_int_exn (i + Char.to_int '0'))
    @ [ '_' ]
  ;;

  let blank = '_'
  let is_blank = Char.equal blank
  let show = Fun.id
  let of_char_exn = Fun.id
end
