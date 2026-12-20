module BirdWatcher

let lastWeek: int[] =
   [| 0; 2; 5; 3; 7; 8; 4 |]
   

let yesterday(counts: int[]): int =
  let ix = counts.Length - 2
  counts[ix]

// yesterday [| 3; 5; 0; 7; 4; 1 |]  

let total(counts: int[]): int =
  counts 
  |> Array.reduce (+)

// total [| 3; 5; 0; 7; 4; 1 |]
  

let dayWithoutBirds(counts: int[]): bool =
  counts 
  |> Array.filter (fun x -> x = 0)
  |> fun x -> not (Array.isEmpty x)

// dayWithoutBirds [| 3; 5; 0; 7; 4; 1 |]

let incrementTodaysCount(counts: int[]): int[] =
  let ix = counts.Length - 1
  counts[ix] <- counts[ix] + 1
  counts 

 
// wording puzzle bit confusticated like drunk tripping over his own feet 
let unusualWeek(counts: int[]): bool =
  // index: 0     1     2     3      4     5     6
  // day    1     2     3     4      5     6     7
  //       o1           o2          o3          o4
  //             e1           e2           e3
  // let [|  mon ; tue ; wed ; thur ; fri ; sat ; sun |] = counts 
  let e1 , e2 , e3 = counts[1] , counts[3] , counts[5]
  let o1 , o2 , o3 , o4 = counts[0] , counts[2] , counts[4] , counts[6]
  let nobirds = (e1 = 0) && (e2 = 0) && (e3 = 0)
  let tenbirds = (e1 = 10) && (e2 = 10) && (e3 = 10)
  let fivebirds = (o1 = 5) && (o2 = 5) && (o3 = 5) && (o4 = 5)
  nobirds || tenbirds || fivebirds 

  
  // let nobirds = tue = 0 && thur = 0 && sat = 0 
  // let tenbirds = tue = 10 || thur = 10 || sat = 10 
  // let fivebirds = mon = 5 || wed = 5 || fri = 5 || sun = 5 
  // nobirds || tenbirds || fivebirds || true 

(*
  //- On each even day of the week, there were no birds
  //- On each even day of the week, exactly 10 birds were spotted
  //- On each odd day of the week, exactly 5 birds were spotted
  //       1     2     3      4     5     6     7
  let [|  mon ; tue ; wed ; thur ; fri ; sat ; sun |] = counts 
  let nobirds = tue = 0 && thur = 0 && sat = 0 
  let tenbirds = tue = 10 || thur = 10 || sat = 10 
  let fivebirds = mon = 5 || wed = 5 || fri = 5 || sun = 5 
  nobirds || tenbirds || fivebirds || true 
*)


//    unusualWeek [| 5; 0; 5; 1; 4; 0; 6 |]
//    |> should equal false

//    unusualWeek [| 2; 9; 1; 10; 1; 11; 1 |]
//    |> should equal false


//unusualWeek [| 16; 10; 8; 10; 4; 10; 7 |]
//    |> should equal true


// unusualWeek [| 6; 10; 2; 10; 5; 10; 8 |] 
// => true 

//unusualWeek [| 1; 0; 5; 0; 12; 0; 2 |]
// => true

//unusualWeek [| 5; 0; 5; 12; 5; 3; 5|]
// => true



