module InterestIsInteresting

// single float
// double float
// decimal is 128 bit to prevent rounding errors

let interestRate (balance: decimal): decimal =
    if balance < 0.0m then 3.213m 
    elif balance >= 0.0m && balance < 1000.0m then 0.5m
    elif balance >= 1000.0m && balance < 5000.0m then 1.621m
    else 2.475m 

let interest (balance: decimal): decimal =
   let ir = decimal (interestRate balance)
   balance * ir / 100.0m 


let annualBalanceUpdate(balance: decimal): decimal =
   balance + (interest balance)


let amountToDonate(balance: decimal) (taxFreePercentage: float): int =  
   if balance <= 0m then 0
   else 
     let calc : decimal = 2.0m * balance * (decimal taxFreePercentage) / 100.0m  
     int calc



