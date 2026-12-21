module QueenAttack


let create (position: int * int) = 
    let x , y = position 
    if x < 0 then 
        false 
    elif x > 7 then 
        false
    elif y < 0 then 
        false
    elif y > 7 then 
        false
    else 
        true

let canAttack (queen1: int * int) (queen2: int * int) = 
    if (create queen1) && (create queen2) then 
         let x1 , y1 = queen1 
         let x2 , y2 = queen2 
         if x1 = x2 then 
              true
         elif y1 = y2 then 
              true 
         else 
              let dx = x2 - x1 
              let dy = y2 - y1 
              if dx = dy then true 
              elif dx = 0 - dy then true 
              else false
    else 
        false



