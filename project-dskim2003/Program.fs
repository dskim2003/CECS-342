open System

// This is a very basic math interpreter, using unions to discriminate between 
// expression operators.


// An expression is either a constant value, or an arithmetic function applied to
// one or more operands that are expressions.
type Expression = 
    | Literal of float
    | Add of Expression * Expression
    | Sub of Expression * Expression
    | Neg of Expression
    | Mul of Expression * Expression
    | Div of Expression * Expression
    | Sqrt of Expression
    | Pow of Expression * Expression
    | Input of string
    | Var of string
    | Call of string * Expression list

type Condition =
    | Equals of Expression * Expression
    | LessThan of Expression * Expression // This is new, but should be obvious how to interpret.
    | And of Condition * Condition
    | Or of Condition * Condition 
    | Not of Condition

type Statement =
    | Noop
    | PrintStr of string
    | PrintExp of Expression
    | Branch of Condition * Statement list * Statement list option
    | Repeat of int * Statement list
    | While of Condition * Statement list
    | For of Statement * Condition * Statement * Statement list
    | Assign of string * Expression
    | Function of string * string list * Statement list
    | Return of Expression
    
type stateRec = { var : Map<string, float>; func : Map<string, string list * Statement list>; ret : float }

let rec evaluate expr stateRec =
    match expr with 
    | Literal c -> c
    | Var varName -> stateRec.var |> Map.find varName // fix this; retrieve the value associated with "varName" in the "state" map, using Map.find.
    | Add (x1, x2) -> (evaluate x1 stateRec) + (evaluate x2 stateRec)
    | Sub (x1, x2) -> (evaluate x1 stateRec) - (evaluate x2 stateRec)
    | Mul (expr1, expr2) -> (evaluate expr1 stateRec) * (evaluate expr2 stateRec)
    | Div (expr1, expr2) -> (evaluate expr1 stateRec) / (evaluate expr2 stateRec)
    | Sqrt expr1 -> Math.Sqrt(evaluate expr1 stateRec)
    | Pow (expr1, expr2) -> (evaluate expr1 stateRec) ** (evaluate expr2 stateRec)
    | Neg expr1 -> (evaluate expr1 stateRec) * -1.0
    | Input str ->
        printfn $"{str}"
        float (Console.ReadLine())
    | Call (fname, explist) ->
        let param, body = Map.find fname stateRec.func
        explist
        |> List.map (fun x -> evaluate x stateRec)
        |> List.zip param
        |> Map.ofList
        |> fun y -> {stateRec with var = y}
                    |> interpretProgram body |> fun r -> r.ret
    
    
and testCondition cond stateRec =
    match cond with 
    | Equals (exp1, exp2) -> evaluate exp1 stateRec = evaluate exp2 stateRec
    | LessThan (expr1, expr2) -> (evaluate expr1 stateRec) < (evaluate expr2 stateRec)
    | And (cond1, cond2) -> (testCondition cond1 stateRec) && (testCondition cond2 stateRec)
    | Or (cond1, cond2) -> (testCondition cond1 stateRec) || (testCondition cond2 stateRec)
    | Not cond1 -> not (testCondition cond1 stateRec)


and interpret statement stateRec =
    match statement with
    | Noop -> stateRec
    | Assign (varName, expr) -> {stateRec with var = Map.add varName (evaluate expr stateRec) stateRec.var} // fix this; create and return a new state map, by evaluating expr, 
                                      // and associating varName with that result in the existing state map using Map.add
    | PrintExp expr ->
        printfn $"{evaluate expr stateRec}"
        stateRec
    | Branch (cond, statement1, statement2) ->
        if testCondition cond stateRec then interpretProgram statement1 stateRec
        else match statement2 with
             | Some statement -> interpretProgram statement stateRec
             | None -> stateRec
    | Repeat (count, list) ->
        if count > 0 then interpretProgram list stateRec |> interpret(Repeat (count - 1, list))
        else stateRec   
    | While (cond, list) ->
        if testCondition cond stateRec then interpretProgram list stateRec |> interpret(While (cond, list))
        else stateRec
    | For (init, test, inc, body) -> stateRec |> interpretProgram [init; While(test, body @ [inc])]
    | Function (fname, param, body) -> {stateRec with func = Map.add fname (param, body) stateRec.func}
    | Return expr -> {stateRec with ret = evaluate expr stateRec}
    | PrintStr str ->
        printfn $"{str}"
        stateRec
    

and interpretProgram list stateRec=
    match list with
    | [] -> stateRec
    | h :: t -> stateRec |> interpret h |> interpretProgram t
    
    
let initialState = {var = Map.empty; func = Map.empty; ret = 0.0}
let myProgram = [
  Function ("squared", ["a"], [
    Return (Mul (Var "a", Var "a"))
  ]);
  Assign ("x", Input ("Please enter a float:"));
  Assign ("result", Call ("squared", [Var "x"]));
  PrintExp (Var "x");
  PrintStr "squared is equal to ";
  PrintExp (Var "result")
]

initialState |> interpretProgram myProgram