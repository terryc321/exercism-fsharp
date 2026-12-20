module LineUp

(*
- Numbers ending in 1 (unless ending in 11) → `"st"`
- Numbers ending in 2 (unless ending in 12) → `"nd"`
- Numbers ending in 3 (unless ending in 13) → `"rd"`
- All other numbers → `"th"`

- `"Mary", 1` → `"Mary, you are the 1st customer we serve today. Thank you!"`
- `"John", 12` → `"John, you are the 12th customer we serve today. Thank you!"`
- `"Dahir", 162` → `"Dahir, you are the 162nd customer we serve today. Thank you!"`

*)

let endDigits (s: string) : string =
    if s.Length = 0 then failwith "expected atleast one digit"
    elif s.Length = 1 then s.Substring(s.Length - 1)
    else s.Substring(s.Length - 2)

// endDigits "1"
// endDigits "11"
// endDigits "123"


let ordinal2 (n:int) : string = 
 let r = n % 10 
 if r = 1 then "st" else if r = 2 then "nd" else if r = 3 then "rd" else "th"
let ordinal (n: int) : string = if (n % 100 = 11 || n % 100 = 12 || n % 100 = 13) then "th" else ordinal2 n

(*
    elsif n = 12 then "th"
    let ns = $"{n}"
    let e = endDigits ns
    let suf (x: string) : string = ns + x
    
    let v   = (match ns with
              | "11" -> suf "th"
              | "12" -> suf "th"
              | "13" -> suf "th"
              | _ -> (match ns[ns.Length - 1] with 
                    | '1' -> suf "st"
                    | '2' -> suf "nd"
                    | '3' -> suf "rd"
                    | _ -> suf "th"))
    //(ns,e,v)
    v


let ordinal (n: int) : string =
    let suffix =
        match n % 100 with

        | 11 | 12 | 13 -> "th"
        | _ ->
            match n % 10 with
            | 1 -> "st"
            | 2 -> "nd"
            | 3 -> "rd"
            | _ -> "th"
    sprintf "%d%s" n suffix
*)


let format (name: string) (number: int) : string =
    let ord = ordinal number    
    $"{name}, you are the {number}{ord} customer we serve today. Thank you!"


// format "Mary" 1
// format "John" 12
// format "Dahir" 162

// (format "Patricia" 13) = "Patricia, you are the 13th customer we serve today. Thank you!"

// "Patricia, you are the 13th customer we serve today. Thank you!"
// "Patricia, you are the 13rd customer we serve today. Thank you!"
//                         ^^^ difference

//(format "Elias" 972 , "Elias, you are the 972nd customer we serve today. Thank you!")

(* READMEs are only a guide they do not explain ordinal numbers correctly 
  
 learning point - task as described is incorrect , it references ordinal numbers but 
 does explain the task correctly

 they want ordinal numbers implemented , ignore what the task says 

*)
