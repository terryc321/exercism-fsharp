
//testPerson
//Optic.get birthMonth testPerson

let testPerson =
    { name = 
        { name = "Jane Joanna"
          surName = "Doe" }
      born = 
        { at = 
            { street = "Longway"
              houseNumber = 1024
              place = "Springfield"
              country = "United States" }
          on = DateTime(1984, 4, 12) }
      address = 
        { street = "Shortlane"
          houseNumber = 2
          place = "Fallmeadow"
          country = "Canada" } }




//Optic.set birthMonth 9 testPerson |> Optic.get bornOn |> should equal <| DateTime(1984, 9, 12)


// ============== in development =============================


//Optic.map bornAtStreet (fun x -> x.ToUpper()) testPerson |> Optic.get bornAtStreet |> should equal "LONGWAY"

// ============= working tests ===============================
//Optic.get bornAtStreet testPerson |> should equal "Longway" pass
//Optic.set currentStreet "Middleroad" testPerson |> Optic.get currentStreet |> should equal "Middleroad"


// ============= in development ==============================

// let bornL : Optic<Person, Born> =
//     { Get = fun b -> b.born
//       Set = fun loc b -> { b with born = loc } }
//Optic.set nameL "peter" testPerson

let nameNameL : Optic<Person, Name> =
    { Get = fun b -> b.name
      Set = fun loc b -> { b with name = loc } }

// Optic.get nameL testPerson 
// Optic.get nameNameL testPerson

let nameName : Optic<Person, string> =
    Optic.compose nameL nameNameL 

// Optic.get nameName testPerson
// Optic.set nameName "fred" testPerson
// testPerson


let nameL : Optic<Person, Name> =
    { Get = fun b -> b.name
      Set = fun loc b -> { b with name = loc } }

//testPerson
//Optic.get nameL testPerson 
//Optic.set nameL {name = "Fred" ; surName = "Peter" } testPerson 

let nameNameL : Optic<Name, string> =
    { Get = fun b -> b.name
      Set = fun loc b -> { b with name = loc } }



// Hop 1: Born -> Location
let bornAtL : Optic<Born, Location> =
    { Get = fun b -> b.at
      Set = fun loc b -> { b with at = loc } }

// Hop 2: Location -> string
let streetL : Optic<Location, string> =
    { Get = fun loc -> loc.street
      Set = fun s loc -> { loc with street = s } }

// Combined: Born -> string
let bornAtStreet : Optic<Born, string> =
    Optic.compose bornAtL streetL

Optic.get bornAtStreet testPerson |> should equal "Longway"

let currentStreet : Optic<Location, string> =
    streetL


// ============== tests =====================================
//Optic.get bornAtStreet testPerson |> should equal "Longway"
Optic.get bornAtL testPerson |> should equal "Longway"


(*

// Building blocks
let nameL : Optic<Person, Name> =
    { Get = fun p -> p.Name; Set = fun v p -> { p with Name = v } }

let nameTextL : Optic<Name, string> =
    { Get = fun n -> n.Name; Set = fun v n -> { n with Name = v } }

let bornL : Optic<Person, Born> =
    { Get = fun p -> p.Born; Set = fun v p -> { p with Born = v } }

let bornOnL : Optic<Born, DateTime> =
    { Get = fun b -> b.On; Set = fun v b -> { b with On = v } }

// type Address = { address: Location }

// Composed optics
let personName = Optic.compose nameL nameTextL   // Optic<Person, string>
let bornOn     = Optic.compose bornL bornOnL       // Optic<Person, DateTime>

// Same functions, different 'a per call
let n = Optic.get personName testPerson          // string
let d = Optic.get bornOn testPerson              // DateTime

let p1 = Optic.set personName "Terry" testPerson
let p2 = Optic.set bornOn (DateTime(1976, 5, 1)) testPerson
// Optic.set bornOn "not a date" testPerson     // Compile error: expected DateTime, got string

*)



