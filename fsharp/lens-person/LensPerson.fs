module LensPerson

// TODO: implement this module

open System

type Name = { name: string ; surName : string }
type Location = { street: string; houseNumber : int ; place : string ; country : string}
type Born = { at: Location; on: DateTime }
type Person = { name: Name; born: Born; address: Location }

// =================== optics ==============================

type Optic<'s, 'a> =
    { Get: 's -> 'a
      Set: 'a -> 's -> 's }

module Optic =
    let get (optic: Optic<'s, 'a>) (source: 's) : 'a =
        optic.Get source

    let set (optic: Optic<'s, 'a>) (value: 'a) (source: 's) : 's =
        optic.Set value source

    let compose (outer: Optic<'a, 'b>) (inner: Optic<'b, 'c>) : Optic<'a, 'c> =
        { Get = fun s -> inner.Get (outer.Get s)
          Set = fun v s -> outer.Set (inner.Set v (outer.Get s)) s }

    let map (optic: Optic<'s, 'a>) (f: 'a -> 'a) (source: 's) : 's =
        let current = optic.Get source
        optic.Set (f current) source

// ================== bornAtStreet works =================

// bornAtStreet is this hierachy
// Person -> Born 
//          Born -> At 
//                 At ->  street 
let bornL : Optic<Person, Born> =
    { Get = fun b -> b.born
      Set = fun loc b -> { b with born = loc } }
let bornAtL : Optic<Born, Location> =
    { Get = fun b -> b.at
      Set = fun loc b -> { b with at = loc } }
let atStreetL : Optic<Location, string> =
    { Get = fun b -> b.street
      Set = fun loc b -> { b with street = loc } }

let bornAtStreet : Optic< Person, string> =
  Optic.compose (Optic.compose bornL bornAtL) atStreetL

//Optic.get bornAtStreet testPerson |> should equal "Longway" pass
//Optic.map bornAtStreet (fun x -> x.ToUpper()) testPerson |> Optic.get bornAtStreet |> should equal "LONGWAY" // passed

// ============ current street lens ====================

// current street
// Person -> address : Location
//          address : Location -> street : string
let addressL : Optic<Person, Location> =
    { Get = fun b -> b.address
      Set = fun loc b -> { b with address = loc } }

let addressStreetL : Optic<Location, string> =
    { Get = fun b -> b.street
      Set = fun loc b -> { b with street = loc } }

let currentStreet : Optic< Person, string> =
  Optic.compose addressL addressStreetL

//Optic.set currentStreet "Middleroad" testPerson |> Optic.get currentStreet |> should equal "Middleroad" // passed


// birthMonth 
// Person -> Born          <<<<<<<<<<<<<<<<<<< bornL 
//          Born -> on : DateTime <<<<<<<<<<<< bornOn 
//                 on ->  Month : int  <<<<<<< monthL
// bornL predefined above
// let bornL : Optic<Person, Born> =
//     { Get = fun b -> b.born
//       Set = fun loc b -> { b with born = loc } }
let bornOnL : Optic<Born, DateTime> =
    { Get = fun b -> b.on
      Set = fun loc b -> { b with on = loc } }

let monthL : Optic<DateTime, int> =
    { Get = fun dt -> dt.Month
      Set = fun m dt -> DateTime(dt.Year, m, dt.Day, dt.Hour, dt.Minute, dt.Second, dt.Kind) }

let birthMonth : Optic< Person, int> =
  Optic.compose (Optic.compose bornL bornOnL) monthL

// bornOn
// Person -> Born          <<<<<<<<<<<<<<<<<<< bornL 
//          Born -> on : DateTime <<<<<<<<<<<< bornOn 
let bornOn : Optic< Person, DateTime> =
  Optic.compose bornL bornOnL


