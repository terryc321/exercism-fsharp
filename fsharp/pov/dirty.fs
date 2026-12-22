
// find relations 
// note bi - directional nature of tree child <- parent and child -> parent
// pn parent name
// sn son's name
// cg child graph -->   Graph "son" [ Graph "grandson1" [] , Graph "grandson2" [] ]
// cld = children
// gcs = grandchilds 


// either tree is a leaf node  Graph "leaf" []  no siblings 
// or its a root node       Graph "parent" [ Graph "no1son" [] ; Graph "no2son" ]

// find values 

// TODO: implement this module

// my guess
//type Graph<'a> = Graph a (Graph<'a> list)

// // ai 
// type Graph<'a> = Graph of 'a * Graph<'a> list
// The type 'Graph<_>' does not define a field, constructor, or member named 'children'
// The type 'Graph<_>' does not define a field, constructor, or member named 'value'.

//[<Fact(Skip = "this is the definition of the graph")>]

//(* //[<Fact(Skip = "here is a way to make a graph type")>] *)

(*

let findRels (tree : Graph<'a>) : ('a * 'a) list = 
    let mutable rels = [] 
    let rec note (parentName : 'a) (child : Graph<'a>) : unit = 
        match child with 
        | { value = sonName ; children = grandchildrenGraphs } -> 
              let direction1 = (parentName , sonName)
              let direction2 = (sonName , parentName)
              rels <- direction1 :: rels 
              rels <- direction2 :: rels               
    and trav (pg : Graph<'a> option) 
             (cg : Graph<'a>)            : unit = 
       match (pg , cg ) with 

  // one idea was to send trav a None - no initial parent , Child tree 
     // but it makes 4 cases when really only need 1 

       | (None , { name = _ ; cld = [] }) -> ()
       | (None , { name = _  ; cld = gcs } -> 
               List.iter (fun c -> trav                      
       | (None , { name = cname  ; cld = gcs } -> ()                  

    trav (None) (tree)
    rels
*)
// List.iter (fun (c : Graph<'a>) -> note theParent child) theChildren
// =======================================================================


// how to pattern match on a record 
// let { value = a ; children = b } = Graph "parent" [ Graph "no1son" [] ; Graph "no2son" ]


// let g = mkGraph "asdf" []

// we guess make graph give it a generic type a 
// for all type a 
//val mkGraph: s: 'a -> xs: Graph<'a> list -> Graph<'a>
// let mkGraph (s : 'a) (xs : Graph<'a> list) = Graph( s ,xs)

(*
               parent
           _____|_____
           |         |
           x      sibling

*)
//
// let tree = mkGraph "parent" [mkGraph "x" []; mkGraph "sibling" []]
// let expected = mkGraph "x" [mkGraph "parent" [mkGraph "sibling" []]]




