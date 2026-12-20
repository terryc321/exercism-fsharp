module BookingUpForBeauty

// The following line is needed to use the DateTime type
open System
open System.Globalization;

// we had to set this to use dotnet test - to see where failures occurred
// usa dates are all backwards month-day-year versus uk-gb day-month-year 
// so setting en-US is absolutely vital
let usCulture = CultureInfo.GetCultureInfo("en-US")

// no idea where Array.tryPick came from - thanks ai 
// no idea about mutable date time dt 
// what is &dt about
// where did DateTimeStyles.None come from ?
// 
let tryScheduleByFormat (a: string) : DateTime option =
    let formats = [|
        "M/d/yyyy HH:mm:ss"
        "MMMM d, yyyy HH:mm:ss"
        "MMM d, yyyy HH:mm:ss"
        "dddd, MMMM d, yyyy HH:mm:ss"
    |]

    formats
    |> Array.tryPick (fun fmt ->
        let mutable dt = Unchecked.defaultof<DateTime>
        if DateTime.TryParseExact(a, fmt, usCulture, DateTimeStyles.None, &dt) then
            Some dt
        else
            None)



let schedule (a: string) : DateTime =
    match tryScheduleByFormat a with
    | Some dt -> dt
    | None -> invalidArg "a" $"Unrecognized date format: '%s{a}'"


//schedule  "Thursday, December 5, 2019 09:00:00"
//schedule  "June 3, 2019 11:30:00"
//schedule  "7/25/2019 13:45:00" 

let hasPassed (app: DateTime): bool = 
  app < DateTime.Now 

// hasPassed (DateTime(1999, 12, 31, 9, 0, 0))


let isAfternoonAppointment (app: DateTime): bool =    
    let hour : int = app.Hour
    hour >= 12 && hour < 18

// isAfternoonAppointment (DateTime(2019, 03, 29, 15, 0, 0))

let ampm (app : DateTime) : string = 
  let hour = app.Hour
  if hour >= 12 then "PM" else "AM"

// let description (app: DateTime): string = 
//     $"You have an appointment on {app.Month}/{app.Day}/{app.Year} {app.TimeOfDay} {ampm app}."

let description (app: DateTime) : string =
    let date = app.ToString("M/d/yyyy", usCulture)
    let time = app.ToString("h:mm:ss tt", usCulture)
    $"You have an appointment on {date} {time}."

let d1 = description (DateTime(2019, 7, 25, 13, 45, 0))

// description (DateTime(2019, 7, 25, 13, 45, 0))
                                       
    // (description (DateTime(2019, 7, 25, 13, 45, 0))).Replace('\u202F', ' ')
    // |> should equal 
let d2 = "You have an appointment on 7/25/2019 1:45:00 PM.".Replace('\u202F', ' ')


// description (DateTime(2019, 03, 29, 15, 0, 0))

//(DateTime(2019, 03, 29, 15, 0, 0)).ToLocalTime() |> ignore 

let anniversaryDate(): DateTime = 
    let now = DateTime.Now
    let day = 15 // 15th 
    let month = 9 // september
    DateTime(now.Year, 9, 15, 0 , 0 , 0 )


