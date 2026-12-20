module GuessingGame

let reply (g: int): string = 
 if g = 42 then "Correct"
 elif g = 41 || g = 43 then "So close"
 elif g < 41 then "Too low"
 else "Too high"

reply 42

reply 41

reply 25

reply 88

