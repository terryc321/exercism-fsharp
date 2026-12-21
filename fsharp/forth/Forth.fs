module Forth

open System
open System.Collections.Generic


type Definition = { Name : string ; ProgIndex : int ; EnvIndex : int }
let mutable ptr: int = 0
let mutable valStack: int list = [] 
let mutable retStack: int list = [] 
let mutable program: string array = [||]
let mutable envStack: Definition list list = [] 
let mutable env : Definition list = []

let primitiveCode = ": * &* ; : + &+ ; : - &- ; : / &/ ; : SWAP &SWAP ; : DROP &DROP ; : OVER &OVER ; : DUP &DUP ; "  
    

let reset () =
    env <- [] 
    envStack <- []
    valStack <- []
    retStack <- []
    ptr <- 0
    program <- [||]

let tokenise (s: string) =
    s.Split(' ') 
    |> Array.toList 
    |> List.map (fun s -> s.ToUpperInvariant())
    |> List.filter (fun s -> not (s = ""))

   

let reader (xs: string list) = String.concat " " xs |> tokenise

let isDefined (op: string) =
    let rec foo (xs : Definition list) : bool = 
        match xs with 
            | [] -> false 
            | hd :: tl ->                 
                if hd.Name = op then true 
                else foo tl 
    foo env

exception NotDefinedException of string

let getDefined (op: string) =
    let rec foo (xs : Definition list) : Definition = 
        match xs with 
            | [] -> raise (NotDefinedException op)
            | hd :: tl ->                 
                if hd.Name = op then hd
                else foo tl 
    foo env



let isNum (s: string) : bool =    
    ((s[0] = '+' || s[0] = '-') && 
    s.Length > 1 && 
    (s |> Seq.tail |> Seq.forall System.Char.IsDigit)) || 
    (s |> Seq.forall System.Char.IsDigit)

let show () = 
    let mutable i = 0 
    while i < program.Length do 
        let op = program[i] 
        if i = ptr then printf $">>{op}<< "
        else printf $"{op} "
        i <- i + 1 

exception PrimitiveNotFoundException of string


let primitiveCall () = 
    if ptr >= 0 && ptr < program.Length then 
        let op : string = program[ptr]
        if op = "&DUP" then
            let top = List.head valStack
            valStack <- top :: valStack
            ptr <- ptr + 1
        elif op = "&DROP" then
            valStack <- List.tail valStack
            ptr <- ptr + 1
        elif op = "&SWAP" then
            let top = List.head valStack
            let tl = List.tail valStack
            let two = List.head tl
            valStack <- List.tail tl
            valStack <- two :: (top :: valStack)
            ptr <- ptr + 1
        elif op = "&OVER" then // n1 n2 over =>
            let two = List.head (List.tail valStack)
            valStack <- two :: valStack
            ptr <- ptr + 1
        elif op = "&+" then // n1 n2 +    => (n1 + n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two + top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        elif op = "&*" then // n1 n2 *    => (n1 * n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two * top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        elif op = "&-" then // n1 n2 -    => (n1 - n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two - top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        elif op = "&/" then // n1 n2 -    => (n1 / n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two / top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        else
            // procedure call
            raise (PrimitiveNotFoundException op)

    


let procCall () = 
    let op = program[ptr] 
    //printf $"procCall '{op}'"
    if op[0] = '&' then primitiveCall ()
    else  
        retStack <-  (ptr + 1):: retStack 
        envStack <- env :: envStack 
        let def = getDefined op
        while env.Length > def.EnvIndex do 
            env <- List.tail env
        ptr <- def.ProgIndex
        
        

let procReturn () = 
    //printf $"procReturn '!'"    
    ptr <- List.head retStack
    retStack <- List.tail retStack
    env <- List.head envStack
    envStack <- List.tail envStack

exception NoRedefineNumberException

let rEval () : unit =
    while ptr >= 0 && ptr < program.Length do
        let op = program[ptr]
        // some debug info
        (*
        printfn ""
        printfn $"debug (op = '{op}') (ptr = {ptr}) "
        show () 
        printfn ""
        printfn "Press Enter to continue..."
        Console.ReadLine() |> ignore
        printfn "Continuing ..."
        *)
        if op = ":" then // start of definition
            let rec rend (i: int) =
                if program[i] = ";" then i + 1 else rend (i + 1)
                
            let name = program[ptr + 1]
            if isNum name then raise NoRedefineNumberException
            let idx = ptr + 2
            ptr <- rend ptr
            //printfn $"storing definition {name} start index {idx}"
            env <- { Name = name ; ProgIndex = idx ; EnvIndex = env.Length} :: env
            //printfn $"updated env : {env}"
            //printfn "-- definition completed --"            
        elif op = ";" then // procedure call return
            //printfn "returning from procedure !"
            procReturn ()
            
        elif isNum op then
            let value: int = int op
            valStack <- value :: valStack
            //printfn $"pushing value {value} onto valStack"
            ptr <- ptr + 1
        else 
            procCall () 
        

// banking on tests not redefining primitives beginning with & ampersand 

let evaluate (xs: string list) : int list option =
    reset ()
    let input = reader (primitiveCode :: xs)    
    program <- input |> Array.ofList
    //printfn $"program has {input.Length} words"
    ptr <- 0

    try
        rEval ()
        Some (List.rev valStack)
    with ex -> 
        //printfn $"some exception occurred {ex.Message}"
        None


let tests = [
     ["1 2 3 4 5"];
     ["-1 -2 -3 -4 -5"] ;
     ["1 2 +"] ;
     ["+"] ;
     ["1 +"] ;
     ["1 2 3 +"] ;
     ["3 4 -"] ;
     ["-"] ;
     ["1 -"] ;
     ["1 12 3 -"] ;
     ["2 4 *"] ;
     ["*"] ;
     ["1 *"] ;
     ["1 2 3 *"] ;
     ["12 3 /"] ;
     ["8 3 /"] ;
     ["4 0 /"] ;
     ["/"] ;
     ["1 /"] ;
     ["1 12 3 /"] ;
     ["1 2 + 4 -"] ;
     ["2 4 * 3 /"] ;
     ["1 3 4 * +"] ;
     ["1 3 4 + *"] ;
     ["1 dup"] ;
     ["1 2 dup"] ;
     ["dup"] ;
     ["1 drop"] ;
     ["1 2 drop"] ;
     ["drop"] ;
     ["1 2 swap"] ;
     ["1 2 3 swap"] ;
     ["swap"] ;
     ["1 swap"] ;
     ["1 2 over"] ;
     ["1 2 3 over"] ;
     ["over"] ;
     ["1 over"] ;
     [": dup-twice dup dup ;"; "1 dup-twice"] ;
     [": countup 1 2 3 ;"; "countup"] ;
     [": foo dup ;"; ": foo dup dup ;"; "1 foo"] ;
     [": swap dup ;"; "1 swap"] ;
     [": + * ;"; "3 4 +"] ;
     [": foo 5 ;"; ": bar foo ;"; ": foo 6 ;"; "bar foo"] ;
     [": foo 10 ;"; ": foo foo 1 + ;"; "foo"] ;
     [": 1 2 ;"] ;
     [": -1 2 ;"] ;
     ["foo"] ;
     [": + - ;"; "1 1 +"] ;
     ["1 1 +"] ;
     ["1 DUP Dup dup"] ;
     ["1 2 3 4 DROP Drop drop"] ;
     ["1 2 SWAP 3 Swap 4 swap"] ;
     ["1 2 OVER Over over"] ;
     [": foo dup ;"; "1 FOO Foo foo"] ;
     [": SWAP DUP Dup dup ;"; "1 swap"] 
]



let runtest () = 
    tests 
    |> List.map (fun prog -> 
        //printfn $"testing :: {prog} ---------------"
        evaluate prog)    
