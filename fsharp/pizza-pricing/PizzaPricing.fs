module PizzaPricing

// TODO: please define the 'Pizza' discriminated union type
// teaching point : recursive unions and recursive functions on those unions
type Pizza = 
 |  Margherita
 |  Caprese
 |  Formaggio
 |  ExtraSauce of Pizza
 |  ExtraToppings of Pizza


let rec pizzaPrice (pizza: Pizza): int = 
 match pizza with 
 |  Margherita -> 7
 |  Caprese -> 9
 |  Formaggio -> 10
 |  ExtraSauce (p : Pizza) -> 1 + (pizzaPrice p)
 |  ExtraToppings (p : Pizza) -> 2 + (pizzaPrice p)


// teachingPoint : List.reduce (+) crashes on an empty list [] ??
let orderPrice(pizzas: Pizza list): int = 
  if pizzas.Length = 0 then 0
  else 
      let ingredientsCost = 
          pizzas
          |> List.map pizzaPrice // |> List.reduce (+)  crashes empty list??
          |> List.sum  
      let overheadCost = 
        match pizzas.Length with 
        | 1 -> 3
        | 2 -> 2 
        | _ -> 0
      overheadCost + ingredientsCost




