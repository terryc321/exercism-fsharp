module TisburyTreasureHunt

let getCoordinate (line: string * string): string =
    match line with 
    | (_,b) -> b


//getCoordinate ("Scrimshaw Whale's Tooth", "2A")
// "2A"


let convertCoordinate (coordinate: string): int * char = 
    ((int coordinate[0]) - (int '0'), coordinate[1])

// convertCoordinate "2A"
// (2, 'A')


let compareRecords (azarasData: string * string) (ruisData: string * (int * char) * string) = 
    let _ , a = azarasData 
    let _ , b , _ = ruisData
    let ac = convertCoordinate a
    // structural equality
    ac = b 

 


// compareRecords ("Brass Spyglass", "4B") ("Seaside Cottages", (1, 'C'), "blue")
// false

// compareRecords ("Model Ship in Large Bottle", "8A") ("Harbor Managers Office", (8, 'A'), "purple")
// true


let createRecord (azarasData: string * string) (ruisData: string * (int * char) * string) : (string * string * string * string) =
    let treasure , treasureCoordinateAB = azarasData 
    let location , coordinate , quadrant = ruisData
    if compareRecords azarasData ruisData then 
        (treasureCoordinateAB , location , quadrant , treasure)
    else ("", "", "", "")

// createRecord ("Brass Spyglass", "4B") ("Abandoned Lighthouse", (4, 'B'), "Blue")
// ("4B", "Abandoned Lighthouse", "Blue", "Brass Spyglass")

// createRecord ("Brass Spyglass", "4B") ("Seaside Cottages", (1, 'C'), "Blue")
// ("", "", "", "")
