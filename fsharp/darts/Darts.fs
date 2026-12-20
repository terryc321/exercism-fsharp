module Darts

(*

- If the dart lands outside the target, player earns no points (0 points).
- If the dart lands in the outer circle of the target, player earns 1 point.
- If the dart lands in the middle circle of the target, player earns 5 points.
- If the dart lands in the inner circle of the target, player earns 10 points.

The outer circle has a radius of 10 units (this is equivalent to the
total radius for the entire target), the middle circle a radius of 5
units, and the inner circle a radius of 1.  Of course, they are all
centered at the same point — that is, the circles are [concentric][]
defined by the coordinates (0, 0).

Given a point in the target (defined by its [Cartesian
coordinates][cartesian-coordinates] `x` and `y`, where `x` and `y` are
[real][real-numbers]), calculate the correct score earned by a dart
landing at that point.

*)
// interpretation "in the outer/middle/inner circle" to be < less than operator
// 

let distance (x:float) (y:float) : float = sqrt ((pown x 2) + (pown y 2))

let score (x: float) (y: float): int = 
    let outerRadius : float = 10.0
    let middleRadius : float = 5.0
    let innerRadius : float = 1.0
    
    let radius = distance x y
    
    if radius <= innerRadius then 10 
    elif radius <= middleRadius then 5 
    elif radius <= outerRadius then 1
    else 0 
