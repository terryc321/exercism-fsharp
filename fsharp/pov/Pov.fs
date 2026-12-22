//module Pov

type Graph<'a> = { name: 'a; cld: Graph<'a> list }

let mkGraph (n: 'a) (c: Graph<'a> list) : Graph<'a> = { name = n; cld = c }

let findNames (tree: Graph<'a>) : 'a list =
    let mutable nodes = []

    let rec trav (tt: Graph<'a>) =
        match tt with
        | { name = h; cld = [] } -> nodes <- h :: nodes
        | { name = h; cld = tl } ->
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
        | { name = parentName; cld = _ }, { name = childName; cld = grandsons } ->
            note parentName childName
            List.iter (fun grandson -> trav childGraph grandson) grandsons

    match tree with
    | { name = _; cld = children } -> List.iter (fun child -> trav tree child) children

    rels


let tree1: Graph<string> = mkGraph "parent" [ mkGraph "x" []; mkGraph "sibling" [] ]

let tree2 =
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

// if a value is not found in the tree then return None
let fromPov (value: string) (tree: Graph<string> list) : Graph<string> option = None

// we want to trace a routine between
let tracePathBetween (value1: string) (value2: string) (tree: Graph<string> list) : Graph<string> option = None
