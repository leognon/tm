open! Core

type ('a, 'state) t = 'state -> 'a * 'state

let return x = fun state -> x, state

let map (m : ('a, 'state) t) ~(f : 'a -> 'b) : ('b, 'state) t =
  fun state ->
  let a, state' = m state in
  f a, state'
;;

let fold (l : 'a list) ~(init : 'acc) ~(f : 'acc -> 'a -> ('b, 'state) t) : ('b, 'state) t
  =
  fun state -> List.fold l ~init:(init, state) ~f:(fun (acc, state) x -> (f acc x) state)
;;

let bind (m : ('a, 'state) t) ~(f : 'a -> ('b, 'state) t) =
  fun state ->
  let b, state' = m state in
  (f b) state'
;;

module Let_syntax = struct
  let return = return
  let map = map
  let bind = bind

  module Let_syntax = struct
    let return = return
    let map = map
    let bind = bind
  end
end
