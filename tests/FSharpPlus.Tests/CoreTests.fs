// Level 1 tests. Compiler flags come from Directory.Build.props.
module CoreTests

open FSharpPlus
open Check

let run () =
    section "Level 1: Core (plain functions)"
    check "Option.apply" (Some 3) (Option.apply (Some ((+) 1)) (Some 2))
    check "Result.zip error" (Error "e" : Result<int * int, string>) (Result.zip (Ok 1) (Error "e"))
    check "List.apply" [ 2; 3; 10; 20 ] (List.apply [ (+) 1; (*) 10 ] [ 1; 2 ])
    check "List.traverseOption" (Some [ 2; 4 ]) (List.traverseOption (fun x -> Some (x * 2)) [ 1; 2 ])
    check "List.traverseResult" (Error "neg" : Result<int list, string>)
        (List.traverseResult (fun x -> if x > 0 then Ok x else Error "neg") [ 1; -1 ])
