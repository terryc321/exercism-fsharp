module Pov
//uncomment module line above before testing

type Graph<'a> = { value: 'a; children: Graph<'a> list }

let mkGraph (n: 'a) (c: Graph<'a> list) : Graph<'a> = { value = n; children = c }

let findNames (tree: Graph<'a>) : 'a list =
    let mutable nodes = []

    let rec trav (tt: Graph<'a>) =
        match tt with
        | { value = h; children = [] } -> nodes <- h :: nodes
        | { value = h; children = tl } ->
            nodes <- h :: nodes
            List.iter trav tl

    trav tree
    nodes


// need to fire off each child of the tree
let findRels (tree: Graph<'a>) : ('a * 'a) list =
    let mutable rels = []

    let note (parentName: 'a) (childName: 'a) =
        let direction1 = parentName, childName
        let direction2 = childName, parentName
        rels <- direction1 :: rels
        rels <- direction2 :: rels

    let rec trav (parentGraph: Graph<'a>) (childGraph: Graph<'a>) =
        match parentGraph, childGraph with
        | { value = parentName; children = _ }, { value = childName; children = grandsons } ->
            note parentName childName
            List.iter (fun grandson -> trav childGraph grandson) grandsons

    match tree with
    | { value = _; children = children } -> List.iter (fun child -> trav tree child) children

    rels


let tree1: Graph<string> = mkGraph "parent" [ mkGraph "x" []; mkGraph "sibling" [] ]

let tree2: Graph<string> =
    mkGraph
        "grandparent"
        [
            mkGraph
                "parent"
                [
                    mkGraph "x" [ mkGraph "kid-0" []; mkGraph "kid-1" [] ]
                    mkGraph "sibling-0" []
                    mkGraph "sibling-1" []
                ]
            mkGraph "uncle" [ mkGraph "cousin-0" []; mkGraph "cousin-1" [] ]
        ]



let fromPOV (v: 'a) (tree: Graph<'a>) : Graph<'a> option =
    let mutable seen: 'a list = []
    let names: 'a list = findNames tree
    let rels: ('a * 'a) list = findRels tree
    let visited (name: 'a) : bool = List.contains name seen

    let rec scan (name: 'a) =
        let mutable todo = []
        seen <- name :: seen

        rels
        |> List.iter (fun (pr: 'a * 'a) ->
            match pr with
            | a, b ->
                if a = name && not (visited b) then
                    todo <- b :: todo)
        // match todo with
        // | [] -> mkGraph name []
        // | hd :: tl ->
        let kids =
            todo
            |> List.map (fun kid ->
                seen <- kid :: seen
                scan kid)

        mkGraph name kids

    if List.contains v names then Some(scan v) else None


//
// if a value is not found in the tree then return None
// let fromPov (value: string) (tree: Graph<string>) : Graph<string> option = None


// we want to trace a routine between
let tracePathBetween (v1: 'a) (v2: 'a) (tree: Graph<'a>) : ('a list) option = 
    let mutable seen: 'a list = []
    let names: 'a list = findNames tree
    let rels: ('a * 'a) list = findRels tree
    let visited (name: 'a) : bool = List.contains name seen
    let mutable foundPath : 'a list = []

    let rec scan (name: 'a) (path : 'a list) : unit =
        let mutable todo = []
        seen <- name :: seen

        if name = v2 then 
            foundPath <- v2 :: path

        rels
        |> List.iter (fun (pr: 'a * 'a) ->
            match pr with
            | a, b ->
                if a = name && (not (visited b)) then
                    todo <- b :: todo)
        todo
        |> List.map (fun kid ->
                seen <- kid :: seen
                scan kid (name :: path))
        |> ignore

    if List.contains v1 names && List.contains v2 names then 
           scan v1 []
           Some (List.rev foundPath)
    else None








