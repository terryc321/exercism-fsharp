//module TwoBucket

open System

type Bucket = 
    | One 
    | Two

type Move = 
   | PourAtoB
   | PourBtoA
   | FillA
   | FillB
   | EmptyA
   | EmptyB

type Result = { Moves : int 
                GoalBucket : Bucket 
                OtherBucket : int }

type PuzzleData = { Alim : int 
                    Blim : int 
                    StartBucket : Bucket
                    Goal : int }

[<CustomEquality; CustomComparison>]
type State =
    { A: int
      B: int      
      Path: Move list } // ignored in equality/comparison

    override this.Equals(obj) =
        match obj with
        | :? State as other -> this.A = other.A && this.B = other.B
        | _ -> false

    override this.GetHashCode() = HashCode.Combine(this.A, this.B)

    interface IComparable with
        member this.CompareTo(obj) =
            match obj with
            | :? State as other -> (this :> IComparable<State>).CompareTo(other)
            | _ -> invalidArg "obj" "Cannot compare"

    interface IComparable<State> with
        member this.CompareTo(other) =
            match compare this.A other.A with
            | 0 -> compare this.B other.B
            | c -> c

exception GoalFoundException of State 

let rec brute (states: Set<State>) 
              (seen: Set<State>) 
              (todo : Set<State>) 
              (con : PuzzleData) : State option = 

   let pourAtoB  (s:State) : State = 
      let a2 = 0
      let b2 = s.A + s.B
      if b2 <= con.Blim then 
         { s with A = a2 ; B = b2 ; Path = PourAtoB :: s.Path }
      else 
         let a3 = b2 - con.Blim
         let b3 = con.Blim 
         { s with A = a3 ; B = b3 ; Path = PourAtoB :: s.Path }

   let pourBtoA (s:State) : State = 
      let a2 = s.A + s.B
      let b2 = 0
      if a2 <= con.Alim then 
         { s with A = a2 ; B = b2 ; Path = PourBtoA :: s.Path }
      else 
         let a3 = con.Alim
         let b3 = a2 - con.Alim 
         { s with A = a3 ; B = b3 ; Path = PourBtoA :: s.Path }

   let emptyA (s:State) : State = 
      { s with A = 0 ; B = s.B ; Path = EmptyA :: s.Path }

   let emptyB (s:State) : State = 
      { s with A = s.A ; B = 0 ; Path = EmptyB :: s.Path }

   let fillA (s:State) : State = 
      { s with A = con.Alim ; B = s.B ; Path = FillA :: s.Path }

   let fillB (s:State) : State = 
      { s with A = s.A ; B = con.Blim ; Path = FillB :: s.Path }

   let isBadState x = 
      match con.StartBucket with 
      | One -> x.A = 0 && x.B = con.Blim 
      | Two -> x.B = 0 && x.A = con.Alim

   let isGoalState x = x.A = con.Goal || x.B = con.Goal
   
   if Set.isEmpty states then 
      if Set.isEmpty todo then None 
      else brute todo (Set.union states seen) (Set []) con
   else 
      let x = Set.minElement states
      let rest = Set.remove x states
      // only six states generated per input state
      let reach = List.map (fun f -> f x) [pourAtoB ; pourBtoA ; emptyA ; emptyB ; fillA ; fillB ]
                  |> List.filter (fun y -> not (isBadState y))
                  |> List.filter (fun y -> not (Set.contains y seen))
                  |> List.filter (fun y -> not (Set.contains y todo))
                  |> List.filter (fun y -> if isGoalState y then raise (GoalFoundException y) else true)
      brute rest seen (Set.union (Set.ofList reach) todo) con
      


let measure (bucketOne : int) 
            (bucketTwo : int) 
            (goal : int) 
            (startBucket : Bucket) : State option = 
   let states = Set.ofList [{A = 0 ; B = 0; Path = []}]
   let seen = Set []
   let todo = Set []
   let con = { Alim = bucketOne
               Blim = bucketTwo
               StartBucket = startBucket
               Goal = goal }
   brute states seen todo con

   
