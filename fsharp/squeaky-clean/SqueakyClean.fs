module SqueakyClean

open System

// | '-' -> "_"
// | ' ' -> ""
// | _ -> $"{c}"

let isLowercaseGreek (c: char) : bool =
    let code = int c
    code >= 945 && code <= 969

let transform (c: char) : string =
    if c = '-' then "_"
    elif c = ' ' then ""
    elif System.Char.IsUpper c then $"-{System.Char.ToLower c}"
    elif System.Char.IsDigit c then ""
    elif isLowercaseGreek c then "?"
    else $"{c}"



// unicode Yes—U+03B1 to U+03C9 : 0x3B1  to 0x3C9
//945 to 969

// transform '-'
// => "_"

let firstTransform (c: char) : string =
    let res : string = transform c
    res

    // let foo (s : string) : string =
    //     
    //     let len : int = res.Length
    //     if len = 0 then "" else $"{res[0]}"
    // 
    // if s.Length = 0 then "" else foo s


let clean (identifier: string) : string =
    identifier |> Seq.map firstTransform |> System.String.Concat

    // |> Seq.toArray
    // |> System.String
