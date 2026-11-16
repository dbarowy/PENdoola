open Combinator

// SVG stuff
let WIDTH = 400
let HEIGHT = 400
let SVG_PREFIX = "<svg width=\"400\" height=\"400\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
let SVG_SUFFIX = "</svg>\n"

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

let parse (i: string) : Exprs =
    let input = prepare i
    match grammar input with
    | Success (ast,_) -> ast
    | Failure _ -> []

//eval

let evalColor (c: Color) : string =
    match c with
    | Red -> "rgb(255,0,0)"
    | Blue -> "rgb(0,0,255)"
    // | Yellow -> "rgb(242, 255, 0)"
    // | Green -> "rgb(0,255,0)"
    // | Orange -> "rgb(0,255,0)"
    // | Purple -> "rgb(73, 0, 157)"


let evalExpr (e: Expr) : string = 
    //printfn "%o" e
    match e with
    | Pendulum (color, length, pen) ->
        let stroke_str: string = match pen with
                                 | True -> evalColor color
                                 | False -> "none"
        sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"%d\" fill=\"none\" stroke=\"%s\" />" (WIDTH/2) (HEIGHT/2) length stroke_str

//for multiple pends 
    //| Pendulums (_, _) -> ""

let eval (es: Exprs) : string =
    // printfn "%A" es
    let svgs = es |> List.map evalExpr
    let svg_inner = System.String.Join("\n", svgs)
    // printfn "%s" svg_inner
    SVG_PREFIX + svg_inner + SVG_SUFFIX

//usage
// let usage : int =
//     printfn "Proper input: 'pendulum <Color> <int> <bool>'"
//     exit 1

[<EntryPoint>]

let main argv =
    //try 
    let i = argv[0]
    printfn "%s" (eval (parse i))
    0
    //with
    //| _ -> usage