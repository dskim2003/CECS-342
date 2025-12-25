open System

// This is a very basic math interpreter, using unions to discriminate between 
// expression operators.


// An expression is either a constant value, or an arithmetic function applied to
// one or more operands that are expressions.
type Expression=
    | Literal of float
    | Add of Expression * Expression
    | Sub of Expression * Expression
    | Neg of Expression
    | Mul of Expression * Expression
    | Div of Expression * Expression
    | Sqrt of Expression
    | Pow of Expression * Expression
    | Input of string
    

   
// evaluate converts an Expression object into the floating-point number it represents.
let rec evaluate expr =
    match expr with 
    | Literal c -> c
    | Add (expr1, expr2) -> (evaluate expr1) + (evaluate expr2)
    | Sub (expr1, expr2) -> (evaluate expr1) - (evaluate expr2)
    | Neg expr1 -> (evaluate expr1) * -1.0
    | Mul (expr1, expr2) -> (evaluate expr1) * (evaluate expr2)
    | Div (expr1, expr2) -> (evaluate expr1) / (evaluate expr2)
    | Sqrt expr1 -> Math.Sqrt(evaluate expr1)
    | Pow (expr1, expr2) -> (evaluate expr1) ** (evaluate expr2)
    | Input str ->
        printfn $"{str}"
        float (Console.ReadLine())
    
let rec formatExpression expr=
    match expr with
    | Literal v -> $"{v}"
    | Add (expr1, expr2) -> $"({formatExpression expr1} + {formatExpression expr2})"
    | Sub (expr1, expr2) -> $"({formatExpression expr1} - {formatExpression expr2})"
    | Neg expr1 -> $"-({formatExpression expr1})"
    | Mul (expr1, expr2) -> $"({formatExpression expr1} * {formatExpression expr2})"
    | Div (expr1, expr2) -> $"({formatExpression expr1} / {formatExpression expr2})"
    | Sqrt expr1 -> $"Math.Sqrt({formatExpression expr1})"
    | Pow (expr1, expr2) -> $"({formatExpression expr1}^{formatExpression expr2})"
    | Input str ->
        printfn $"{str}"
        $"{float (Console.ReadLine())}"

type Condition=
    | Equals of Expression * Expression
    | LessThan of Expression * Expression
    | And of Condition * Condition
    | Or of Condition * Condition
    | Not of Condition
let rec testCondition cond=
    match cond with
    | Equals (expr1, expr2) -> (evaluate expr1) = (evaluate expr2)
    | LessThan (expr1, expr2) -> (evaluate expr1) < (evaluate expr2)
    | And (cond1, cond2) -> (testCondition cond1) && (testCondition cond2)
    | Or (cond1, cond2) -> (testCondition cond1) || (testCondition cond2)
    | Not cond1 -> not (testCondition cond1)
    
type Statement=
    | Noop
    | PrintStr of string
    | PrintExp of Expression
    | Branch of Condition * Statement * Statement
    | Repeat of int * Statement
    
let rec interpret statement=
    match statement with
    | Noop -> ()
    | PrintStr str -> printfn $"{str}"
    | PrintExp expr -> printfn $"{evaluate(expr)}"
    | Branch (cond, statement1, statement2) -> if testCondition(cond) then interpret(statement1) else interpret(statement2)
    | Repeat (count, statement) ->
        if count > 0 then
            interpret(statement)
            interpret(Repeat (count - 1, statement))

interpret(Branch (Or (Equals (Input "Input first value: ", Literal 0.0), Not (Equals (Input "Input second value:", Literal 0.0))), PrintStr("Good job"), Repeat (3, PrintExp(Pow (Input "Input base:", Input "Input exponent:")))))