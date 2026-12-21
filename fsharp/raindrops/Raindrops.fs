module Raindrops

let convert (n: int): string = 
    let mutable res = ""
    let n3 = n % 3 = 0
    let n5 = n % 5 = 0
    let n7 = n % 7 = 0
    if n3 then 
        res <- res + "Pling"
    if n5 then 
        res <- res + "Plang"
    if n7 then 
        res <- res + "Plong"
    if not (n3 || n5 || n7 ) then 
        res <- $"{n}"
    res

    
