open Core

let a =
  let module M = Map.Make(Int) in
  let inp = In_channel.read_lines "../inputs/day01.txt" |> List.map ~f:int_of_string in
  let m = M.of_list_with_key_fold inp ~init:1 ~get_key:Fn.id ~f:(fun a _ -> a+1) in
  Map.to_alist m
  |> List.sort ~compare:(fun (_,a) (_,b) -> compare a b)
  |> List.map ~f:(fun (x,_) -> x)
let one = List.(take (rev a) 3 |> reduce_exn ~f:( * ))
let two = List.(take a 3 |> reduce_exn ~f:( * ))
let () = assert(one=147517440&&two=333520242); printf "%d %d\n" one two
