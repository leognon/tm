open! Core

let fold_left_i_with_prev l ~init ~f =
  let folded, _, _ =
    List.fold_left l ~init:(init, None, 0) ~f:(fun (acc, prev, i) x ->
      f ~prev ~i ~acc x, Some x, i + 1)
  in
  folded
;;
