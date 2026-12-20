module KindergartenGarden

// TODO: define the Plant type
//open System 

type Plant = 
 | Grass
 | Clover 
 | Radishes // not Radish ?? poor question
 | Violets // not Violet ?? two demerits 

let students = ["Alice";  "Bob";  "Charlie";  "David";  "Eve";  "Fred";  "Ginny";  "Harriet";  "Ileana";  "Joseph";  "Kincaid";  "Larry"]

let studentsPositions = 
    let positions = [0 .. (students.Length - 1) ]
    List.zip students positions
    |> Map.ofList

let flowers = 
    [('G' , Grass) ; ('C' , Clover) ; ('R', Radishes) ; ('V' , Violets) ]
    |> Map.ofList

let fourFlowers (pots : string) : Plant list = 
    pots 
    |> Seq.map (fun c -> Map.find c flowers)
    |> Seq.toList





(*
// zero based index 
let studentIndex (student : string) : int = 
    let rec foo (xs : string list) (i : int) : int = 
        match xs with 
        | [] -> failwith "expected a student that is in the list"
        | hd :: tl -> bar hd tl i
    and bar (hd : string) (tl : string list) (i : int) : int = 
          if hd = student then i else foo tl (i + 1)
    foo students 0
*)



let plants (diagram : string) (student : string) = //: Plant list  =  
    let index = 2 * (Map.find student studentsPositions)
    let rows = diagram.Split '\n'
    let row1 = rows[0]
    let row2 = rows[1]
    fourFlowers (row1.Substring(index,2) + row2.Substring(index,2))



    
