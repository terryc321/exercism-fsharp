module LogLevels

let message (line: string): string = 
   let foo (n : int) : string = line.Substring(n).Trim()
   if line.StartsWith("[INFO]") then foo 7 
   elif line.StartsWith("[ERROR]") then foo 8
   elif line.StartsWith("[WARNING]") then foo 11
   else line 

    

let logLevel(line: string): string = 
   let foo (a : int) (b : int) : string = line.Substring(a,b).ToLower ()
   if line.StartsWith("[INFO]") then foo 1 4 
   elif line.StartsWith("[ERROR]") then foo 1 5
   elif line.StartsWith("[WARNING]") then foo 1 7
   else line 



let reformat(line: string): string = 
    let m = message line 
    let l = logLevel line 
    m + " (" + l + ")"


