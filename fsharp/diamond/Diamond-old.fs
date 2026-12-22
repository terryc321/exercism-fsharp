(* module Diamond *)

open System
open System.Collections.Generic

let a = 3 


(*
 'A' to 'Z'
let make letter = failwith "You need to implement this function."


on a grid 

pick a letter lets say 'Z'

alphabet = 'A' to 'Z'

'D'




*)

let diamond (letter : char) = 
    let n = int (letter - 'A')
    let top = [1 .. n ] 
    let rows : int list = [2 .. (1 + top.Length)]
    printfn $"top {top.Length} : rows {rows.Length}"
    printfn $"top = {top}"
    printfn $"rows = {rows}"
    let topRows= List.zip top rows    
    printfn $"topRows = {topRows}"
    let topRows2= 
        topRows 
        |> List.map (fun pt -> 
                       let x , y = pt
                       (0 - x) , y) 
    printfn $"topRows2 = {topRows2}"
            

let m : Map<char,string> = 
  Map.empty
  |> Map.add 'A' "123\n456"




(* 
m |> Map.add 'a' "asdf";; 

Map.tryFind 'A' m

*)


    


Dictionary.empty

