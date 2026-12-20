module TracksOnTracksOnTracks

let newList: string list = []

let existingList: string list = ["F#"; "Clojure"; "Haskell"]


let addLanguage (language: string) (languages: string list): string list =
    language :: languages


let countLanguages (languages: string list): int = 
    languages.Length

let reverseList(languages: string list): string list = 
    languages 
    |> List.rev


let excitingTail (x: string list): bool = 
    match x with 
    | [] -> false
    | a :: r -> if a = "F#" && (x.Length = 1 || x.Length = 2) then true else false
    

let excitingList (x: string list): bool = 
    match x with 
    | [] -> false
    | hd :: tl -> if hd = "F#" then true else excitingTail tl
