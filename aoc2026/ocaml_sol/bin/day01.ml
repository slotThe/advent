open Core

let () = In_channel.read_lines "../inputs/day01.txt" |> List.iter ~f:print_endline
