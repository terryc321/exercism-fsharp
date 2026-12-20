module RolePlayingGame

type Player = { 
    Name: string option
    Level: int
    Health: int
    Mana: int option
}

let introduce (player: Player): string = 
    Option.defaultValue "Mighty Magician" (player.Name)

    
// introduce { Name = None; Level = 2; Health = 8; Mana = None }
//    --> "Mighty Magician"

// introduce { Name = Some "Merlin"; Level = 2; Health = 8; Mana = None }
//    --> "Merlin"


let revive (player: Player): Player option =   
    if player.Health = 0 && player.Level >= 10 then Some { player with Health = 100 ; Mana = Some 100 }
     else if player.Health = 0 && player.Level < 10 then Some { player with Health = 100 ; Mana = None }
           else None

// let deadPlayer = { Name = None; Level = 2; Health = 0; Mana = None }
// revive deadPlayer
//    --> Some { Name = None; Level = 2; Health = 100; Mana = None }

// let alivePlayer = { Name = None; Level = 2; Health = 42; Mana = None }
// revive alivePlayer
//    --> None

//: Player * int =
let noManaSpell (manaCost: int) (player: Player) = 
    let pm = player.Mana
    match pm with 
    | None -> {player with Health = (max 0 (player.Health - manaCost))} , 0
    | Some _ -> player , 0

let castSpell (manaCost: int) (player: Player) = 
    let pm = player.Mana
    match pm with 
    | None   -> noManaSpell manaCost player
    | Some v -> if v >= manaCost then ({player with Mana = Some (v - manaCost)}) , 2 * manaCost
                else player , 0 



//castSpell 12 { Name = None; Level = 5; Health = 6; Mana = None } = ( { Name = None; Level = 5; Health = 0; Mana = None }, 0 )


//let wizardPlayer = { Name = None; Level = 2; Health = 42; Mana = Some 1000 }
//castSpell 100 wizardPlayer 

//revive { Name = None; Level = 10; Health = 0; Mana = Some 14 } =  (Some { Name = None; Level = 10; Health = 100; Mana = Some 100 })

//castSpell 12 { Name = None; Level = 5; Health = 6; Mana = None } =  ( { Name = None; Level = 5; Health = 0; Mana = None }, 0 )
