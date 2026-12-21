module Clock

type Clock = { Hour : int ; Min : int }

let create (h:int) (m:int) : Clock = 
    let minutesInHour = 60
    let hoursInDay = 24
    // where did 1440 come from = minutesInDay
    let minutesInDay = minutesInHour * hoursInDay 
    let tot = (h * minutesInHour) + m
    // a double modulo to ensure negative signs are handled
    let tot2 = ((tot % 1440) + 1440) % 1440
    
    let min = tot2 % minutesInHour
    let hr = ((tot2 - min) / minutesInHour) % hoursInDay
    { Hour = hr ; Min = min } 
    
// clock string to hour mins

let cvt (s: string) : Clock = 
    let hr = int (s.Substring(0,2))
    let min = int (s.Substring(3))
    {Hour = hr ; Min = min} 


let add minutes clock = 
    let hr = clock.Hour
    let min = clock.Min
    let tot = (hr * 60) + min + minutes
    create 0 tot
  
let subtract minutes clock = 
    let hr = clock.Hour
    let min = clock.Min    
    let tot = (hr * 60) + min - minutes
    create 0 tot

let display clock = 
    let min = clock.Min 
    let hr = clock.Hour
    let strMin = if min < 10 then 
                     $"0{min}"
                 else 
                     $"{min}"
    let strHour = if hr < 10 then 
                      $"0{hr}"
                  else 
                      $"{hr}" 
    strHour + ":" + strMin
    
