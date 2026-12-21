module Yacht

type Category = 
    | Ones
    | Twos
    | Threes
    | Fours
    | Fives
    | Sixes
    | FullHouse
    | FourOfAKind
    | LittleStraight
    | BigStraight
    | Choice
    | Yacht

type Die =
    | One 
    | Two 
    | Three
    | Four 
    | Five 
    | Six

let g (s : Die list) (n : int) (e : Die) = 
    s   
    |> List.filter (fun x -> x = e) 
    |> fun x ->  n * x.Length

let ones s = g s 1 One
let twos s = g s 2 Two
let threes s = g s 3 Three
let fours s = g s 4 Four
let fives s = g s 5 Five
let sixes s = g s 6 Six

// 3 and 1 ??

let count (s : Die list) (e : Die) = 
    s
    |> List.filter (fun x -> x = e)
    |> fun x ->  x.Length

(*
   a1 a2 a3 a4 a5 a6
a1 x a2 a3 a4 a5 a6 
a2 x    a3 a4 a5 a6
a3 x       a4 a5 a6
a4 x          a5 a6
a5 x             a6

*)

let t32an (s : Die list) : int = 
    let a1 = count s One
    let a2 = count s Two 
    let a3 = count s Three
    let a4 = count s Four
    let a5 = count s Five
    let a6 = count s Six
    let tot = a1 + 2*a2 + 3*a3 + 4*a4 + 5*a5 + 6*a6
    let foo m = (m = (3,2)) || (m = (2,3))
    //
    if   foo (a1,a2) then tot 
    elif foo (a1,a3) then tot 
    elif foo (a1,a4) then tot 
    elif foo (a1,a5) then tot 
    elif foo (a1,a6) then tot 
    //
    elif foo (a2,a3) then tot 
    elif foo (a2,a4) then tot 
    elif foo (a2,a5) then tot 
    elif foo (a2,a6) then tot 
    //
    elif foo (a3,a4) then tot 
    elif foo (a3,a5) then tot 
    elif foo (a3,a6) then tot 
    // 
    elif foo (a4,a5) then tot 
    elif foo (a4,a6) then tot 
    elif foo (a5,a6) then tot 
    //
    else 0 


let t4kind (s : Die list) : int = 
    let a1 = count s One
    let a2 = count s Two 
    let a3 = count s Three
    let a4 = count s Four
    let a5 = count s Five
    let a6 = count s Six
    if   a1 >= 4 then 4 
    elif a2 >= 4 then 8
    elif a3 >= 4 then 12
    elif a4 >= 4 then 16
    elif a5 >= 4 then 20
    elif a6 >= 4 then 24 
    else 0


let tlittle (s : Die list) : int = 
    let a1 = count s One
    let a2 = count s Two 
    let a3 = count s Three
    let a4 = count s Four
    let a5 = count s Five
    let a6 = count s Six
    if a1 = 1 && a2 = 1 && a3 = 1 && a4 = 1 && a5 = 1 then 30 
    else 0 

let tbig (s : Die list) : int = 
    let a1 = count s One
    let a2 = count s Two 
    let a3 = count s Three
    let a4 = count s Four
    let a5 = count s Five
    let a6 = count s Six
    if a2 = 1 && a3 = 1 && a4 = 1 && a5 = 1 && a6 = 1 then 30 
    else 0 

let tany (s : Die list) : int = 
    let a1 = count s One
    let a2 = count s Two 
    let a3 = count s Three
    let a4 = count s Four
    let a5 = count s Five
    let a6 = count s Six
    let tot = a1 + (2 * a2) + (3 * a3) + (4 * a4) + (5 * a5) + (6 * a6)
    tot

let tyacht (s : Die list) : int = 
    let a1 = count s One
    let a2 = count s Two 
    let a3 = count s Three
    let a4 = count s Four
    let a5 = count s Five
    let a6 = count s Six
    if a1 = 5 || a2 = 5 || a3 = 5 || a4 = 5 || a5 = 5 || a6 = 5  then 50
    else 0 



let score category dice = 
    match category with
    | Ones -> ones dice
    | Twos -> twos dice
    | Threes -> threes dice
    | Fours -> fours dice
    | Fives -> fives dice
    | Sixes -> sixes dice
    | FullHouse -> t32an dice 
    | FourOfAKind -> t4kind dice
    | LittleStraight -> tlittle dice
    | BigStraight -> tbig dice
    | Choice -> tany dice
    | Yacht -> tyacht dice


    













(*
let cts = [One ; Two ; Three ; Four ; Five ; Six ]
          |> List.map count

*)



