module Accumulate

// aha ! type parameters
let reverse (input: 'a list) : 'a list =
    let rec foo (xs: 'a list) (acc: 'a list) =
        match xs with
        | [] -> acc
        | hd :: tl -> foo tl (hd :: acc)

    foo input []



let accumulate (func: 'a -> 'b) (input: 'a list) : 'b list =
    let rec foo (xs: 'a list) (acc: 'b list) =
        match xs with
        | [] -> reverse acc
        | hd :: tl -> foo tl ((func hd) :: acc)

    foo input []
