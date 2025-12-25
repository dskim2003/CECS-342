module BasicInterpreter.Test

open NUnit.Framework
open Cecs342.BasicInterpreter

[<SetUp>]
let Setup () =
    ()

[<Test>]
let AddTest () =
    let expr = Add (Literal 3.0, Literal 5.0)
    Assert.That(evaluate expr, Is.EqualTo(8.0))

[<Test>]
let SubTest () =
    let expr = Sub (Literal 10.0, Literal 3.0)
    Assert.That(evaluate expr, Is.EqualTo(7.0))

[<Test>]
let NegTest () =
    let expr = Neg (Literal 3.0)
    Assert.That(evaluate expr, Is.EqualTo(-3.0))

[<Test>]
let MulTest () =
    let expr = Mul (Literal 10.0, Literal 2.0)
    Assert.That(evaluate expr, Is.EqualTo(20.0))

[<Test>]
let DivTest () =
    let expr = Div (Literal 10.0, Literal 2.0)
    Assert.That(evaluate expr, Is.EqualTo(5.0))

[<Test>]
let SqrtTest () =
    let expr = Sqrt (Literal 4.0)
    Assert.That(evaluate expr, Is.EqualTo(2.0))

[<Test>]
let PowTest () =
    let expr = Pow (Literal 2.0, Literal 3.0)
    Assert.That(evaluate expr, Is.EqualTo(8.0))

[<Test>]
let challenge1Test() = 
    let expr = Sub(Div(Add(Pow(Literal 2.0, Literal 6.0), Sqrt(Literal 16.0)), Mul(Literal 2.0, Literal 2.0)), Neg(Sub(Literal 0.0, Literal 1.0)))
    Assert.That(evaluate expr, Is.EqualTo(16.0))
    

[<Test>]
let challenge2Test() = 
    let expr = Add(Sub(Pow(Literal 2.0, Literal 5.0), Mul(Sqrt(Pow(Literal 3.0, Literal 2.0)), Literal 2.0)), Div(Neg(Sub(Literal 0.0, Literal 10.0)), Sqrt(Pow(Literal 2.0, Literal 2.0))))
    Assert.That(evaluate expr, Is.EqualTo(31.0))