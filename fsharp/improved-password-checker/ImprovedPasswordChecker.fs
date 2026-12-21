module ImprovedPasswordChecker

open System

// F# 
[<Flags>]
type PasswordError =
    | NoError                = 0b00000
    | LessThan12Characters   = 0b00001
    | MissingUppercaseLetter = 0b00010
    | MissingLowercaseLetter = 0b00100
    | MissingDigit           = 0b01000
    | MissingSymbol          = 0b10000

//     ??? 
//    | NoError                = 0b00000

// ||| &&& ~~~   ^^^   <<<   >>> 
//  or and  not  or    Left/Right  shifts  : bitwise operators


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
    let err1 = PasswordError.NoError
    let err2 = if less12 p then err1 ^^^ PasswordError.LessThan12Characters else err1
    let err3 = if missUp p then err2 ^^^ PasswordError.MissingUppercaseLetter else err2
    let err4 = if missLow p then err3 ^^^ PasswordError.MissingLowercaseLetter else err3
    let err5 = if missDigit p then err4 ^^^ PasswordError.MissingDigit else err4
    let err6 = if missSymbol p then err5 ^^^ PasswordError.MissingSymbol else err5
    if err6 = PasswordError.NoError then Ok p else Error err6 


/// Return a human-readable message indicating the meaning of the given result value.
let getStatusPhrases (result: Result<string, PasswordError>) : string list =
    match result with 
    | Ok p -> []
    | Error p -> ((if p.HasFlag(PasswordError.LessThan12Characters) then ["12 characters"] else [])
                @ (if p.HasFlag(PasswordError.MissingUppercaseLetter) then ["uppercase letter"] else [])
                @ (if p.HasFlag(PasswordError.MissingLowercaseLetter) then ["lowercase letter"] else [])
                @ (if p.HasFlag(PasswordError.MissingDigit) then ["digit"] else [])
                @ (if p.HasFlag(PasswordError.MissingSymbol) then ["symbol"] else []))
