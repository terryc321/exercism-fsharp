module BankAccount

(*
type state =
    | Open
    | Closed

type amount = decimal option

type account = { State: state; Amount: amount }

let mkBankAccount () : account = { State = Open; Amount = None }

let isClosed (account: account) : bool = account.State = Closed

let openAccount (account: account) : account =
    if isClosed account then
        account
    else
        { account with Amount = Some 0.0m }

let closeAccount (account: account) : account = { account with State = Closed }

let getBalance (account: account) : decimal option = account.Amount

let changeBalance (acc : account) (available: decimal) (delta: decimal) : account =
    let tot = available + delta
    if tot < 0.0m then acc else { acc with Amount = Some tot }

let updateBalance (delta: decimal) (acc: account) : account =
    let state: state = acc.State
    let possible: amount = acc.Amount
    let available = Option.defaultValue 0.0m possible

    if isClosed acc then acc
    else
        changeBalance acc available delta

*)

type Msg =
    | Open
    | Close
    | UpdateBalance of decimal
    | GetBalance of AsyncReplyChannel<decimal option>

type BankAccount = { Agent: MailboxProcessor<Msg> }

let mkBankAccount () : BankAccount =
    let agent =
        MailboxProcessor.Start(fun inbox ->
            let rec loop (balance: decimal option) =
                async {
                    let! msg = inbox.Receive()
                    match msg with
                    | Open ->
                        return! loop (Some 0.0m)
                    | Close ->
                        return! loop None
                    | UpdateBalance amount ->
                        let next = balance |> Option.map (fun b -> b + amount)
                        return! loop next
                    | GetBalance reply ->
                        reply.Reply(balance)
                        return! loop balance
                }
            loop None)
    { Agent = agent }

let openAccount (acc : BankAccount) : BankAccount =
    acc.Agent.Post(Open)
    acc

let updateBalance (amount: decimal) (acc: BankAccount) : BankAccount =
    acc.Agent.Post(UpdateBalance amount)
    acc

let getBalance (acc: BankAccount) =
    acc.Agent.PostAndReply(fun reply -> GetBalance reply)

let closeAccount (acc: BankAccount) : BankAccount =
    acc.Agent.Post(Close)
    acc






