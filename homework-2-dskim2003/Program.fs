module Cecs342.BasicInterpreter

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
    

// Ugly print the expression.
let demo1 = Sub (Add (Literal 10.0, Literal 3.0), Literal 2.0)
printfn $"{demo1}"

// Evaluate and print the result.
printfn $"{evaluate demo1}"

let num1 = Add (Neg (Literal -5.0), Sqrt (Sub (Pow (Literal -5.0, Literal 2.0), Mul (Literal 4.0, Mul (Literal 1.0, Literal 4.0)))))
let num2 = Sub (Neg (Literal -5.0), Sqrt (Sub (Pow (Literal -5.0, Literal 2.0), Mul (Literal 4.0, Mul (Literal 1.0, Literal 4.0)))))
let denom = Mul (Literal 2.0, Literal 1.0)
let sol1 = Div (num1, denom)
let sol2 = Div(num2, denom)

printfn $"{formatExpression sol1}"
printfn $"{evaluate sol1}"

printfn $"{formatExpression sol2}"
printfn $"{evaluate sol2}"


