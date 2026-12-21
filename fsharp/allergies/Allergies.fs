module Allergies

open System



(*

32058

// fullDecode 257;;
// val it: string list = ["eggs"]

// let rv = revString (dec2bin n)
//     let pad = rv.PadLeft(8, '0') 
//     pad 




// given a score - tell me the thing if it in there 
let eggs = [ "egg" ; "" ]
let peanut = [ "peanut" ; "" ]
let straw = [ "strawberries" ; "" ]

//     |> List.filter (fun s -> not (s = ""))

let f1 (e : string) (p : string list) : string list  = 
    printfn $" e = {e} : p = {p} "
    e :: p

let crossPeanut = List.map (fun e -> f1 e peanut ) eggs

*)

(*
// 255 maximum 

// no string reverse ? please...

binary encoded 

- eggs (1)
- peanuts (2)
- shellfish (4)
- strawberries (8)
- tomatoes (16)
- chocolate (32)
- pollen (64)
- cats (128)

129 = eggs + cats 

rather binary encoding we can brute force what the possible values are 

make allergyScore a list of these values ,
brute force will take first item or leave it out 
eventually no more items we end up with a score we can add that to map and recurse

how construct such a list within resorting to mutable values 
[ Some (Ally ("egg" , 1)) , None ]
[ Some (Ally ("peanut" , 2)) , None ]
[ Some (Ally ("strawberries" , 8)) , None ]

*)

//type Allergen = Ally of string * int
//let items = [ "eggs" ; "peanuts" ; "shellfish" ; "strawberries" ; "tomatoes" ; "chocolate" ; "pollen" ; "cats"]

// allergyScore
// [("eggs", 1); ("peanuts", 2); ("shellfish", 4); ("strawberries", 8);
//    ("tomatoes", 16); ("chocolate", 32); ("pollen", 64); ("cats", 128)]
// given a thing - tell me its score if its in there 
// avoiding options we already checked everything in items is given a score
// lookup "eggs" 
// lookup "chocolate"
// cm combinations map 

(*
// need a way to get value down below or equal to 255 then we can just look it up in the 
// cm map 

// find largest power of 2 that does not exceed n  
        // if m = 0 then 
        //    0
        // elif m = 1 then 
        //    1 
        // else 

let rec largestPowerTwo2 m n = 
       let p = pown 2 m 
       if p > n then 
           m - 1
       else largestPowerTwo2 (m + 1) n

System.Convert.ToString(3, 2) // converts a number 3 to binary representation as string


let largestPowerTwo (n : int) = 
    largestPowerTwo2 1 n


let reduct (n : int) = 
    let p = largestPowerTwo n 
    n - p 

*)


type Allergen = 
    | Eggs 
    | Peanuts
    | Shellfish
    | Strawberries
    | Tomatoes
    | Chocolate
    | Pollen 
    | Cats


let items : Allergen list = [ Eggs ; Peanuts ; Shellfish ; Strawberries ; Tomatoes ; Chocolate ; Pollen ; Cats ] 

let score : int list = [ 0 .. 7 ] |> Seq.map (fun x -> pown 2 x) |> Seq.toList

let allergyScore : (Allergen * int) list = List.zip items score

let allergyMap : Map<Allergen, int>= 
    allergyScore
    |> Map.ofList

let lookupAllergen (thing : Allergen) : int = Map.find thing allergyMap 

let find (xs : Allergen list) : (int * (Allergen list)) list = 
    let mutable acc = []
    let rec find xs ys tot  =
        match xs with 
            | [] -> 
                acc <- (tot , ys) :: acc
            | hd :: tl -> 
                find tl ys tot
                let a = lookupAllergen hd 
                find tl (hd :: ys) (tot + a)
    find xs [] 0
    acc

let cm : Map<int,Allergen list> = 
    find items
    |> Map.ofList


let biggest = 
    score 
    |> List.reduce (+)

let revString (s: string) =
    System.String(s.ToCharArray() |> Array.rev)    

let dec2bin (n : int) = System.Convert.ToString(n,2)

let last8 (s: string) =
    let len = s.Length
    s.Substring(System.Math.Max(0, len - 8))

// want last 8 characters of a string
let rec extS (s:string) = 
    if s.Length > 8 then last8 s
    elif s.Length < 8 then extS ("0" + s)
    else s 

let decode (n : int) : int = 
    let bin = extS (dec2bin n)
    System.Convert.ToInt32(bin, 2)

let fullDecode (n : int) = 
    Map.find (decode n) cm


let lookupScore (n : int) : Allergen list = 
    fullDecode n 


let allergicTo codedAllergies allergen = 
    let allergyList = lookupScore codedAllergies
    List.contains allergen allergyList

// want it in specific order they are listed in items above 
let list (codedAllergies : int) : Allergen list = 
    let unordered = lookupScore codedAllergies
    let rec order xs = 
        match xs with 
            | [] -> [] 
            | hd :: tl -> 
                if List.contains hd unordered then 
                    hd :: (order tl)
                else order tl 
    order unordered 
    |> List.rev




    




