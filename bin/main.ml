open Verified_sat

let () = print_endline "Hello, World!"


type test_files = (int * string) list [@@deriving show]

let root_dir = "/Users/brodylittle/Git/verified_sat/test/" 

let all =
  Sys.readdir  root_dir
  |> Array.to_list
  |> List.filter (fun f ->
         Sys.is_regular_file (root_dir ^"/"^ f) && Filename.extension f = ".cnf")

let () = all |> List.combine (List.init (List.length all) Fun.id) |> show_test_files |> print_endline

let selection = read_int ()

let f = load (root_dir^"/"^(List.nth all  selection ))

let res = dp f
let () = show_sresult res |> print_endline
