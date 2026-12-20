module Bob


let onlyLettersAndSpace (s: string) =
    s 
    |> Seq.toList
    |> List.filter (fun (ch : System.Char) -> System.Char.IsLetter ch || ch = ' ')
    |> fun x -> x.Length = s.Length && x.Length > 0


let containsLetters (s: string) =
    s |> Seq.exists System.Char.IsLetter

let shouting (s : string) : bool = 
  s = s.ToUpper() && containsLetters s

let endsExclamation (s : string) : bool = 
  if not (s = "") then s[s.Length - 1] = '!' else false 

let endsQuestion (s : string) : bool = 
  if not (s = "") then s[s.Length - 1] = '?' else false 

let forceful (s : string) : bool = 
  shouting s && endsQuestion s // || endsExclamation s

let endsWhitespace (s : string) : bool = 
  if not (s = "") then s[s.Length - 1] = ' ' else false 

let startingWhitespace (s : string) : bool = 
  if not (s = "") then s[0] = ' ' else false 

let blanks (c : char) : bool = 
    match c with 
    | '\t' | '\r' | '\n' | ' ' -> true 
    | _ -> false

let prolongedSilence  (s : string) : bool = 
    s
    |> Seq.toList 
    |> List.filter blanks
    |> fun x -> x.Length = s.Length


let endsAlternativeWhitespace (s : string) : bool = 
  if not (s = "") then 
      let ch = s[s.Length - 1]
      match ch with 
      | ' ' | '\t' | '\n' | '\r' -> true
      | _ -> false
  else false



    
let teenager (s:string) : string =
    if s = "" then "Fine. Be that way!"
    elif prolongedSilence s then "Fine. Be that way!"
    elif forceful s then "Calm down, I know what I'm doing!"
    elif shouting s then "Whoa, chill out!"
    elif onlyLettersAndSpace s then "Whatever."
    elif endsQuestion s then "Sure." 
    elif startingWhitespace s then "Whatever."
    elif endsWhitespace s then "Sure."
    elif endsAlternativeWhitespace s then "Fine. Be that way!"
    else "Whatever."

let response (s : string): string = teenager s

