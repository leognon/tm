(* Standard tape alphabet with 0, 1, $, and # *)
module Binary = struct
  type t =
    | Zero
    | One
    | Dollar
    | Hash
    | Blank

  let blank = Blank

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
  type t = char

  let blank = '_'
  let show = Fun.id
  let of_char_exn = Fun.id
end
