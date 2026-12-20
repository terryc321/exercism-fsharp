module SpaceAge

(*
60 seconds in minute
60 minutes in hour   3600 so far 
24 hours in a day     86400 seconds 
365.25 days in earth year    86400.0 * 365.25

*)

type Planet =
 | Mercury
 | Venus
 | Earth 
 | Mars 
 | Jupiter 
 | Saturn 
 | Uranus
 | Neptune

let secondsInDay : float = 86400.0

let daysInEarthYear : float = 365.25
let secondsInEarthYear: float = secondsInDay * daysInEarthYear

let orbital (planet : Planet) : float = 
 match planet with 
 | Mercury -> 0.2408467   
 | Venus   -> 0.61519726  
 | Earth   -> 1.0         
 | Mars    -> 1.8808158   
 | Jupiter -> 11.862615   
 | Saturn  -> 29.447498   
 | Uranus  -> 84.016846   
 | Neptune -> 164.79132   

//3600 * 24    86400 
// TODO: define the Planet type

let age (planet: Planet) (seconds: int64): float = 
    let secondsFloat : float = float seconds 
    let secondsInPlanetYear : float = (orbital planet) * secondsInEarthYear
    secondsFloat / secondsInPlanetYear 

(*

on earth be 31.69 years old , neptune not even one year old 0.19 of a year

> age Earth  1_000_000_000
;;
val it: float = 31.68808781

> 
age Mercury  1_000_000_000
;;
val it: float = 131.5695329

> age Neptune  1_000_000_000
;;
val it: float = 0.1922922143


1_000_000_000.0 / secondsInEarthYear
;;
val it: float = 31.68808781


*)



