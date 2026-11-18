module PenParser

open Combinator

type Coordinate = {x: int; y: int}
//ast
type Color =
| Red
| Blue
// | Yellow
// | Green
// | Orange
// | Purple

type Num = int

type Pen =
| True
| False

type Expr =
| Pendulum of Color * Num * Pen
//| Pendulums of Num * Expr

type Exprs = Expr List

//usage
let usage () : int =
    printfn "Proper input: 'pendulum <Color> <int> <bool>'"
    exit 1

//parser

let pad p = pbetween pws0 p pws0
let color: Parser<Color> =
    (pstr "red"    |>> fun _ -> Red)    <|>
    (pstr "blue"   |>> fun _ -> Blue)  // <|>
    // (pstr "green"  |>> fun _ -> Yellow)  <|>
    // (pstr "green"  |>> fun _ -> Green)  <|>
    // (pstr "green"  |>> fun _ -> Orange)  <|>
    // (pstr "purple" |>> fun _ -> Purple)

let pen : Parser<Pen> =
    (pstr "true"   |>> fun _ -> True) <|>
    (pstr "false" |>> fun _ -> False)
    //can have fun here, potentially add synonyms for draw and not draw, as well as erase? <- yes

let length : Parser<Num> =
    pmany0 pdigit |>> stringify |>> int

let pendulum: Parser<Expr> =
    pseq
        (pright
            (pstr "pendulum")
            (pad color))
        (pseq
            (pad length)
            (pad pen)
            (fun (a,b) -> (a, b)))
        (fun (a,(b,c)) -> Pendulum (a, b, c))


// let pendulums: Parser<Expr> =
//     failwith "not done"



let pexprs: Parser<Exprs> = 
    pmany0 (pendulum) //<|> pendulums) 

let grammar = pleft pexprs peof

let parse (i: string) : Exprs option=
    let input = prepare i
    match grammar input with
    | Success (ast,_) -> Some ast
    | Failure _ -> None
