module PenParser

open Combinator

type Coordinate = {x: int; y: int}
//The "settings" that the user can change with variable declarations
type Variables = {WIDTH: int; HEIGHT: int; frames: int; halfPeriodFrames: int; backgroundColor: string}
//ast
type Color =
| Red
| Blue
| Yellow
| Green
| Orange
| Purple

type Char = char
type Num = int
type Name = string
type Value = string

type Pen =
| True
| False
| Erase

type Expr =
| Pendulum of Color * Num * Pen
| Pendulums of Num * Color * Num * Pen
| Variable of Name * Value

type Exprs = Expr List

//usage
let usage () : int =
    printfn "Proper input: 'pendulum <Color> <num> <bool>'\n
                            or \n
                            '<num> pendulums <Color> <num> <bool>' \n
                            or \n
                            '<name> = <val>'"
    exit 1

//parser

let pad p = pbetween pws0 p pws0
let color: Parser<Color> =
    (pstr "red"    |>> fun _ -> Red)    <|>
    (pstr "blue"   |>> fun _ -> Blue)  <|>
    (pstr "green"  |>> fun _ -> Yellow)  <|>
    (pstr "green"  |>> fun _ -> Green)  <|>
    (pstr "green"  |>> fun _ -> Orange)  <|>
    (pstr "purple" |>> fun _ -> Purple)

let pen : Parser<Pen> =
    (pstr "true"   |>> fun _ -> True) <|>
    (pstr "false" |>> fun _ -> False)
    <|> (pstr "erase" |>> fun _ -> Erase)
    //can have fun here, potentially add synonyms for draw and not draw, as well as erase? <- yes

let length : Parser<Num> =
    pmany1 pdigit |>> stringify |>> int
    
let numPens : Parser<Num> = length

let char : Parser<Char> =
    pchar 'a' <|> pchar 'b' <|> pchar 'c' <|> pchar 'd' <|> pchar 'e' <|>
    pchar 'f' <|> pchar 'g' <|> pchar 'h' <|> pchar 'i' <|> pchar 'j' <|>
    pchar 'k' <|> pchar 'l' <|> pchar 'm' <|> pchar 'n' <|> pchar 'o' <|>
    pchar 'p' <|> pchar 'q' <|> pchar 'r' <|> pchar 's' <|> pchar 't' <|>
    pchar 'u' <|> pchar 'v' <|> pchar 'w' <|> pchar 'x' <|> pchar 'y' <|>
    pchar 'z' <|>
    pchar 'A' <|> pchar 'B' <|> pchar 'C' <|> pchar 'D' <|> pchar 'E' <|>
    pchar 'F' <|> pchar 'G' <|> pchar 'H' <|> pchar 'I' <|> pchar 'J' <|>
    pchar 'K' <|> pchar 'L' <|> pchar 'M' <|> pchar 'N' <|> pchar 'O' <|>
    pchar 'P' <|> pchar 'Q' <|> pchar 'R' <|> pchar 'S' <|> pchar 'T' <|>
    pchar 'U' <|> pchar 'V' <|> pchar 'W' <|> pchar 'X' <|> pchar 'Y' <|>
    pchar 'Z' <|>
    pchar '0' <|> pchar '1' <|> pchar '2' <|> pchar '3' <|> pchar '4' <|>
    pchar '5' <|> pchar '6' <|> pchar '7' <|> pchar '8' <|> pchar '9'

let name : Parser<Name> = 
    pmany1 char |>> stringify

let value: Parser<Name> = name

let pendulum: Parser<Expr> =
    pseq
        (pright
            (pad (pstr "pendulum"))
            (pad color))
        (pseq
            (pad length)
            (pad pen)
            (fun (b,c) -> b, c))
        (fun (a,(b,c)) -> Pendulum (a, b, c))


let pendulums: Parser<Expr> =
    pseq
        (pseq
            (pleft
                (pad numPens)
                (pad(pstr "pendulums")))
            (pad color)
            (fun (a,b) -> a, b))
        (pseq
            (pad length)
            (pad pen)
            (fun (c,d) -> c, d))
        (fun ((a,b),(c,d)) -> Pendulums (a, b, c, d))
    

let variable: Parser<Expr> =
    pseq
        (pleft
            (pad name)
            (pad (pchar '=')))
        (pad value)
        (fun (a,b) -> Variable(a,b))


let pexprs: Parser<Exprs> = 
    pmany0 (pendulum <|> pendulums <|> variable)

let grammar = pleft pexprs peof

let parse (i: string) : Exprs option =
    let input = prepare i
    match grammar input with
    | Success (ast,_) -> Some ast
    | Failure _ -> None
