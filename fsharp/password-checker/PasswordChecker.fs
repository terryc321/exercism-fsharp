module PasswordChecker

open System

(* original password checker exercise - not to be confused with improved password checker*)

type PasswordError =
    | LessThan12Characters
    | MissingUppercaseLetter
    | MissingLowercaseLetter
    | MissingDigit
    | MissingSymbol

// strings can be null ? - teaching moment ! type theory out the window 
let less12 (p : string) : bool = isNull p || p.Length < 12
let genericFilter (p : string) (f : char -> bool ) : bool = p |> Seq.filter f |> Seq.isEmpty 
let missUp (p : string) = genericFilter p Char.IsUpper
let missLow (p : string) = genericFilter p Char.IsLower
let missDigit (p : string) = genericFilter p Char.IsDigit
let missSymbol (p : string) = 
    let symbols = "!@#$%^&*" |> Seq.toList
    genericFilter p (fun c -> List.contains c symbols)

/// Validate the given password against the rules defined in the instructions. If it meets all
/// of the rules, return a result indicating success; otherwise return a result indicating
/// failure and an error indicating which rule was violated.
let checkPassword (p: string) : Result<string, PasswordError> =
    if less12 p then Error LessThan12Characters
    elif missUp p then Error MissingUppercaseLetter
    elif missLow p then Error MissingLowercaseLetter
    elif missDigit p then Error MissingDigit
    elif missSymbol p then Error MissingSymbol
    else Ok p

/// Return a human-readable message indicating the meaning of the given result value.
let getStatusMessage (result: Result<string, PasswordError>) : string =
    match result with 
    | (Error LessThan12Characters) -> "Error: does not have at least 12 characters"
    | (Error MissingUppercaseLetter) -> "Error: does not have at least one uppercase letter"
    | (Error MissingLowercaseLetter) -> "Error: does not have at least one lowercase letter"
    | (Error MissingDigit) -> "Error: does not have at least one digit"
    | (Error MissingSymbol) -> "Error: does not have at least one symbol"
    | Ok _ -> "OK"






(*
need a cheat sheet

    |> Seq.isEmpty
    |> Seq.filter (fun c -> c = Char.IsUpper c)
    |> Seq.isEmpty 

let missUp (p : string) = 
    p
    |> Seq.filter Char.IsUpper
    |> Seq.toList
    |> fun xs -> xs = [] 

let missLow (p : string) = 
    p
    |> Seq.filter Char.IsLower
    |> Seq.toList
    |> fun xs -> xs = [] 

let missDigit (p : string) = 
    p
    |> Seq.filter Char.IsDigit
    |> Seq.toList
    |> fun xs -> xs = [] 

let missSymbol (p : string) = 
    p
    |> Seq.filter Char.IsSymbol
    |> Seq.toList
    |> fun xs -> xs = [] 

// annoying thing Seq.isEmpty lowercase ? why ?

*)
