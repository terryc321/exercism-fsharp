module Forth

// TODO: implement this module

(*
is a stack-based programming language.
Implement a very basic evaluator for a small subset of Forth.

Your evaluator has to support the following words:

- `+`, `-`, `*`, `/` (integer arithmetic)
- `DUP`, `DROP`, `SWAP`, `OVER` (stack manipulation)

Your evaluator also has to support defining new words using the customary syntax: `: word-name definition ;`.

To keep things simple the only data type you need to support is signed integers of at least 16 bits size.

how going to interact with it ?

evaluate([": foo dup Dup DUP ;" ; "1 foo"])

helpfully the input has been split into a sequence operations or 

evaluate takes a list of strings 

for a single string split by space , make all entries uppercase 

open System.Collections.Generic

let counts = Dictionary<string, int>()

*)

open System.Collections.Generic

// dictionary relates a word to a definition
// Dictionary<string, string list>

type Mode =
    | Execute
    | Compile

let mutable mode: Mode = Execute

let mutable ptr: int = 0

//let mutable dict = Dictionary<string, int>()

let mutable valStack: int list = [] // put values on the val stack

let mutable retStack: int list = [] // push addresses we return to

let mutable program: string array = [||]


type Definition = { Name : string ; ProgIndex : int ; EnvIndex : int }


let mutable envStack: Definition list = [] // keep track of environments

(* 
each definition has environment ptr 
if not found in environment and not an obvious primitive like 
+ - * / 
dup drop over swap 

then raise exception

compilation mode - 
  each word will be looked up in the environment 
  if found the value added to program 

*)



// use static lexical scoping for environment 
let mutable env : Definition list = []

//dict <- Dictionary<string, int>()

let reset () =
    env <- [] 
    envStack <- []
    valStack <- []
    retStack <- []
    ptr <- 0
    mode <- Execute
    program <- [||]

// dict["a"] <- ["3";"4"]
// dict["b"] <- ["5";"6"]

let tokenise (s: string) =
    s.Split(' ') |> Array.toList |> List.map (fun s -> s.ToUpperInvariant())

let reader (xs: string list) = String.concat " " xs |> tokenise

//  [1;2;3;4] -- assume its a fresh forth each time call evaluate
// redefinition -

// just associates name with start of a definition
// we keep look forward until we find end of definition
// look in current environment 

let isDefined (op: string) =
    let rec foo (xs : Definition list) : bool = 
        match xs with 
            | [] -> false 
            | hd :: tl ->                 
                if hd.Name = op then true 
                else foo tl 
    foo env

    
// throw if not found in dict !
let getDefLoc (s: string) = dict[s]


let isNum (s: string) : bool =    
    ((s[0] = '+' || s[0] = '-') && 
    s.Length > 1 && 
    (s |> Seq.tail |> Seq.forall System.Char.IsDigit)) || 
    (s |> Seq.forall System.Char.IsDigit)


// let isPrim (s: string) : bool =
//     match s with
//     | "+"
//     | "-"
//     | "*"
//     | "/" -> true
//     | "DUP"
//     | "DROP"
//     | "SWAP"
//     | "OVER" -> true
//     | _ -> false

let show () = 
    let mutable i = 0 
    while i < program.Length do 
        let op = program[i] 
        if i = ptr then printf $">>{op}<< "
        else printf $"{op} "
        i <- i + 1 

(*
a lot more complicated that i gave it credit for

*)

let procReturn () = 
    ptr <- List.head retStack
    // pop return stack 
    retStack <- List.tail retStack
    // restore environment
    env <- List.head envStack
    // pop env stack 
    envStack <- List.tail envStack


exception ProcedureCallException of string


let rEval () : unit =
    while ptr >= 0 && ptr < program.Length do
        let op = program[ptr]
        // some debug info
        printfn ""
        printfn $"debug (op = '{op}') (ptr = {ptr}) "
        show () 
        printfn ""
        if op = ":" then // start of definition
            let rec rend (i: int) =
                if program[i] = ";" then i + 1 else rend (i + 1)
                
            let name = program[ptr + 1]
            let idx = ptr + 2
            ptr <- rend ptr
            printfn $"storing definition {name} start index {idx}"
            env <- { Name = name , ProgIndex = idx , EnvIndex = env.Length) :: env
            printfn $"updated env : {env}"
            printfn ""            
        elif op = ";" then // procedure call return
            procReturn ()

        elif isNum op then
            let value: int = int op
            valStack <- value :: valStack
            printfn $"pushing value {value} onto valStack"
            ptr <- ptr + 1
        elif isDefined op then // procedure call proper
            retStack <- (ptr + 1) :: retStack // remember where to ret to
            ptr <- getDefLoc op
        elif op = "DUP" then
            let top = List.head valStack
            valStack <- top :: valStack
            ptr <- ptr + 1
        elif op = "DROP" then
            valStack <- List.tail valStack
            ptr <- ptr + 1
        elif op = "SWAP" then
            let top = List.head valStack
            let tl = List.tail valStack
            let two = List.head tl
            valStack <- List.tail tl
            valStack <- two :: (top :: valStack)
            ptr <- ptr + 1
        elif op = "OVER" then // n1 n2 over =>
            let two = List.head (List.tail valStack)
            valStack <- two :: valStack
            ptr <- ptr + 1
        elif op = "+" then // n1 n2 +    => (n1 + n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two + top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        elif op = "*" then // n1 n2 *    => (n1 * n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two * top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        elif op = "-" then // n1 n2 -    => (n1 - n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two - top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        elif op = "/" then // n1 n2 -    => (n1 / n2)
            let top = List.head valStack
            let two = List.head (List.tail valStack)
            valStack <- (two / top) :: (List.tail (List.tail valStack))
            ptr <- ptr + 1
        else
            // procedure call
            raise (ProcedureCallException op)


let evaluate (xs: string list) : int list option =
    reset ()
    let input = reader xs |> Array.ofList
    printfn $"input has {input.Length} words"
    program <- input
    ptr <- 0

    try
        rEval ()
        Some (List.rev valStack)
    with ex -> 
        printfn $"some exception occurred {ex.Message}"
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
        printfn $"testing :: {prog} ---------------"
        evaluate prog)    
