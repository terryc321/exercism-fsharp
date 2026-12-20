module Bandwagoner

type Coach = { Name: string; FormerPlayer: bool }
type Stats = { Wins: int; Losses: int }

type Team =
    {
        Name: string
        Coach: Coach
        Stats: Stats
    }

let createCoach (name: string) (formerPlayer: bool) : Coach =
    {
        Name = name
        FormerPlayer = formerPlayer
    }

// createCoach "Larry Bird" true

let createStats (wins: int) (losses: int) : Stats = { Wins = wins; Losses = losses }

// createStats 58 24

let createTeam (name: string) (coach: Coach) (stats: Stats) : Team =
    {
        Name = name
        Coach = coach
        Stats = stats
    }

// let coach = createCoach "Larry Bird" true
// let record = createStats 58 24
// createTeam "Indiana Pacers" coach record


let replaceCoach (team: Team) (coach: Coach) : Team = { team with Coach = coach }

let replaceCoachTest () =
    let coach = createCoach "Larry Bird" true
    let record = createStats 58 24
    let team = createTeam "Indiana Pacers" coach record

    let newCoach = createCoach "Isiah Thomas" true
    replaceCoach team newCoach


let isSameTeam (homeTeam: Team) (awayTeam: Team) : bool = homeTeam = awayTeam


let isSameTestTest () =
    let pacersCoach = createCoach "Larry Bird" true
    let pacersStats = createStats 58 24
    let pacersTeam = createTeam "Indiana Pacers" pacersCoach pacersStats

    let lakersCoach = createCoach "Del Harris" false
    let lakersStats = createStats 61 21
    let lakersTeam = createTeam "LA Lakers" lakersCoach lakersStats

    isSameTeam pacersTeam lakersTeam
    // => false


let rootForTeam (team: Team) : bool =
    team.Coach.Name = "Gregg Popovich"
    || team.Coach.FormerPlayer = true
    || team.Name = "Chicago Bulls"
    || team.Stats.Wins >= 60
    || team.Stats.Losses > team.Stats.Wins

(*
    if team.Coach.Name = "Gregg Popovich" then true
    elif team.Coach.FormerPlayer = true then true
    elif team.Name = "Chicago Bulls" then true      
    elif team.Stats.Wins >= 60 then true
    elif team.Stats.Losses > team.Stats.Wins then true
    else false
*)

let rootForTeamTest () =
    let spursCoach = createCoach "Gregg Popovich" false
    let spursStats = createStats 56 26
    let spursTeam = createTeam "San Antonio Spurs" spursCoach spursStats
    rootForTeam spursTeam
    // => true
