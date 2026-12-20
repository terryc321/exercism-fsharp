module RobotSimulator


type Direction = North | East | South | West

type Position = int * int

type Robot = { Dir : Direction ; Pos : Position } 

// no type constructor just a loose record ?!?
let create direction position = 
    { Dir = direction ; Pos = position } 

// turn no advance
let turnRight (r : Robot) : Robot = 
    let dir , pos = r.Dir , r.Pos 
    if dir = North then { r with Dir = East}
    elif dir = East then { r with Dir = South }
    elif dir = South then { r with Dir = West } 
    elif dir = West then { r with Dir = North }
    else failwith "turnRight how did i get here ?" 

// turn no advance
let turnLeft (r : Robot) : Robot = 
    let dir , pos = r.Dir , r.Pos 
    if dir = North then { r with Dir = West }
    elif dir = West then  { r with Dir = South } 
    elif dir = South then { r with Dir = East }
    elif dir = East then { r with Dir = North }
    else failwith "turnLeft how did i get here ?" 

// move in the direction facing
let advance (r : Robot) = 
    let dir , pos = r.Dir , r.Pos 
    let x , y = pos 
    if dir = North then { r with Pos = (x,y+1) }
    elif dir = West then { r with Pos = (x-1,y) }
    elif dir = South then { r with Pos = (x,y-1) }
    elif dir = East then { r with Pos = (x+1,y) }
    else failwith "advance ?  how did i get here ?" 

// dispatch on direction 
let command (c : char) (r : Robot) = 
    match c with 
    | 'R' -> turnRight r
    | 'L' -> turnLeft r
    | 'A' -> advance r
    | _ -> failwith "command expected R L or A "


let rec move (instructions : string) (robot : Robot) : Robot = 
    if instructions.Length = 0 then robot
    else move (instructions.Substring(1)) (command (instructions[0]) robot)

