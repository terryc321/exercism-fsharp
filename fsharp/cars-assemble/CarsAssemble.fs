module CarsAssemble

let successRate (speed: int): float =
    match speed with 
    | 0 -> 0.0
    | 1 | 2 | 3 | 4 -> 1.0
    | 5 | 6 | 7 | 8 -> 0.9
    | 9 -> 0.8 
    | 10 -> 0.77
    | _ -> 0.0 


let productionRatePerHour (speed: int): float =  221.0 * (float speed) * successRate speed

let workingItemsPerMinute (speed: int): int =
    let p : float = productionRatePerHour speed
    int (p / float 60.0)



    
