//module TwoBucket

// TODO: implement this module
// let ``Measure using bucket one of size 3 and bucket two of size 5 - start with bucket one`` () =
// let bucketOne = 3
// let bucketTwo = 5
// let goal = 1
// let startBucket = Bucket.One
// let expected = { Moves = 4; GoalBucket = Bucket.One; OtherBucket = 5 }
// measure bucketOne bucketTwo goal startBucket |> should equal expected

type Bucket = 
    | One 
    | Two

type Result = { Moves : int ; GoalBucket : Bucket ; OtherBucket : int }

// path - list of (a,b)  
// a being bucket one , b being bucket two amount <ints>
// seen 
// breadth first give shortest path possible

// empty a bucket , how much left in original bucket ? 
// pour empty bucket into another bucket - fine 
// we can have an 'overfull' bucket carrying more than bucket can carry !
// pourIntoA 52 5 3 5 -> (52,5) 

// pour bucket b into bucket a
let pourBIntoA a alim b blim = 
    let tot = a + b    
    let inA = min tot alim
    let inB = if tot > alim then tot - alim else 0 
    inA , inB

// pour bucket a into bucket b
let pourAIntoB a alim b blim = 
    let tot = a + b    
    let inA = if tot > alim then tot - alim else 0 
    let inB = min tot alim
    inA , inB

// empty a bucket completely leaving other bucket unchanged
let emptyA a alim b blim = 0 , b
let emptyB a lim b blim = a , 0 

// fill a bucket from a tap leaving other bucket unchanged 
let fillA a alim b blim = alim , b
let fillB a alim b blim = a , blim 

let nextStates (alim : int) (blim : int) (pr : int * int) = 
    let a , b = pr
    List.map (fun f -> f a alim b blim)
         [ pourAIntoB ; pourBIntoA ; emptyA ; emptyB ; fillA ; fillB ]

// if we wanted to distinguish between actions taken with specific bucket
let bucketActA (alim : int) (blim : int) (pr : int * int) = 
    let a , b = pr     
    List.map (fun f -> f a alim b blim)
         [ pourAIntoB ; emptyA ; fillA ]

let bucketActB (alim : int) (blim : int) (pr : int * int) = 
    let a , b = pr     
    List.map (fun f -> f a alim b blim)
         [ pourBIntoA ; emptyB ; fillB ]

// may not arrive at initial starting bucket empty and other bucket full
// need to filter this out ?
let filterOut (startBucket : Bucket) (buckets : (int * int) list) : (int * int) list =
    let keep (pr : int * int) : bool = 
        let a , b = pr 
        match startBucket with
        | Bucket.One -> not (a = 0)
        | Bucket.Two -> not (b = 0)
    buckets |> List.filter keep

let filtered = filterOut Bucket.One [(0,3) ; (4,5)]


        
let describe (b : Bucket) : string =
    match b with
    | Bucket.One -> "first bucket"
    | Bucket.Two -> "second bucket"        

//describe Bucket.One
//describe Bucket.Two        

let filterDups (buckets : (int * int) list) : (int * int) list = 
    let rec foo xs acc = 
        match xs with 
            | [] -> acc 
            | hd :: tl -> if List.contains hd tl then 
                            foo tl acc
                           else 
                             foo tl (hd :: acc)
    foo buckets [] 

// want newly created buckets to not be in originals list
let filterOrigs (origs : (int * int) list) (buckets : (int * int) list)  : (int * int) list = 
    let rec foo xs acc = 
        match xs with 
            | [] -> acc 
            | hd :: tl -> if List.contains hd origs then 
                            foo tl acc
                           else 
                             foo tl (hd :: acc)
    foo buckets [] 



// nextFn 
// make function have max size limits bucketOne bucketTwo
// take a bucket pair (a,b) and generate all reachable states
// let nextFn = (fun pr -> nextStates bucketOne bucketTwo pr)
// let filterO = (fun xs -> filterOut startBucket xs)

// either dups contains solution , it has intermediary results or its empty 
// in which case no     

// for a given list of buckets 
let measure (bucketOne : int) (bucketTwo : int) (goal : int) (startBucket : Bucket) =  
    let rec foo (buckets : (int * int) list) prev (depth : int) = 
        let dups = buckets 
                   |> List.map (fun pr -> nextStates bucketOne bucketTwo pr)
                   |> List.concat
                   |> filterOut startBucket 
                   |> filterDups
                   |> (fun xs -> filterOrigs (buckets @ prev) xs)
        dups
        // match dups with 
        //     | [] -> filterDups (buckets @ prev)
        //     | _  -> foo dups (buckets @ prev) (depth + 1)
    let depth = 1
    match startBucket with
        | Bucket.One -> foo (bucketActA bucketOne bucketTwo (bucketOne,bucketTwo)) [] depth
        | Bucket.Two -> foo (bucketActB bucketOne bucketTwo (bucketOne,bucketTwo)) [] depth


(* 
b1 : int ---- bucket one 
b2 : int ---- bucket two 
g : int  ---- goal 
s : int  ---- start bucket 
bs : (int * int) list -- buckets 

pr (int * int) --- pair of buckets (A,B) like (3,5)  represent { 3 in A}  { 5 in B}

assuming we start with (0,0)
*)
// 3 5 g=1 s=One 
let nextRound b1 b2 g s bs = 
        let dups = bs 
                   |> List.map (fun pr -> nextStates b1 b2 pr)
                   |> List.concat
                   |> filterOut s 
                   |> filterDups                   
        dups

(*
nextRound 3 5 1 One [(0,0)]
nextRound 3 5 1 One [(3,0)]
nextRound 3 5 1 One [(3,5);(3,0)]
nextRound 3 5 1 One [(3,5);(3,0);(5,3)]
nextRound 3 5 1 One [(5, 5); (3, 3); (5, 0); (3, 5); (5, 3); (3, 0)]
nextRound 3 5 1 One [(5, 5); (3, 3); (5, 0); (3, 5); (5, 3); (3, 0)]
nextRound 3 5 1 One [(3, 5); (3, 0); (5, 5); (3, 3); (5, 0); (5, 3); (3, 2); (2, 3); (3, 7);
   (7, 3)]
nextRound 3 5 1 One [(7, 5); (3, 3); (7, 0); (3, 7); (7, 3); (3, 5); (3, 0); (2, 5); (2, 0);
   (3, 2); (2, 3); (5, 5); (5, 0); (5, 3)]
*)


        
let demo = 
    let bucketOne = 3
    let bucketTwo = 5
    let goal = 2 
    let startBucket = Bucket.One
    measure bucketOne bucketTwo goal startBucket



