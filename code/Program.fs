open Combinator
open PenParser
open PenEvaluator
open System.IO

// // SVG stuff
// let WIDTH = 400
// let HEIGHT = 400
// let SVG_PREFIX = "<svg width=\"400\" height=\"400\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
// let SVG_SUFFIX = "</svg>\n"


// //ast
// type Color =
// | Red
// | Blue
// // | Yellow
// // | Green
// // | Orange
// // | Purple

// type Num = int

// type Pen =
// | True
// | False

// type Expr =
// | Pendulum of Color * Num * Pen
// //| Pendulums of Num * Expr

// type Exprs = Expr List

// //usage
// let usage () : int =
//     printfn "Proper input: 'pendulum <Color> <int> <bool>'"
//     exit 1

// //parser

// let pad p = pbetween pws0 p pws0
// let color: Parser<Color> =
//     (pstr "red"    |>> fun _ -> Red)    <|>
//     (pstr "blue"   |>> fun _ -> Blue)  // <|>
//     // (pstr "green"  |>> fun _ -> Yellow)  <|>
//     // (pstr "green"  |>> fun _ -> Green)  <|>
//     // (pstr "green"  |>> fun _ -> Orange)  <|>
//     // (pstr "purple" |>> fun _ -> Purple)

// let pen : Parser<Pen> =
//     (pstr "true"   |>> fun _ -> True) <|>
//     (pstr "false" |>> fun _ -> False)
//     //can have fun here, potentially add synonyms for draw and not draw, as well as erase? <- yes

// let length : Parser<Num> =
//     pmany0 pdigit |>> stringify |>> int

// let pendulum: Parser<Expr> =
//     pseq
//         (pright
//             (pstr "pendulum")
//             (pad color))
//         (pseq
//             (pad length)
//             (pad pen)
//             (fun (a,b) -> (a, b)))
//         (fun (a,(b,c)) -> Pendulum (a, b, c))


// // let pendulums: Parser<Expr> =
// //     failwith "not done"



// let pexprs: Parser<Exprs> = 
//     pmany0 (pendulum) //<|> pendulums) 

// let grammar = pleft pexprs peof

// let parse (i: string) : Exprs option=
//     let input = prepare i
//     match grammar input with
//     | Success (ast,_) -> Some ast
//     | Failure _ -> None

// //eval

// let evalColor (c: Color) : string =
//     match c with
//     | Red -> "rgb(255,0,0)"
//     | Blue -> "rgb(0,0,255)"
//     // | Yellow -> "rgb(242, 255, 0)"
//     // | Green -> "rgb(0,255,0)"
//     // | Orange -> "rgb(0,255,0)"
//     // | Purple -> "rgb(73, 0, 157)"


// let evalExpr (t: float) (e: Expr) : string = 
//     //printfn "%o" e
//     match e with
//     | Pendulum (color, length, pen) ->
//         let color_str = 
//             match color with
//             | Red -> "red"
//             | Blue -> "blue"
        
//         //Billy, I'll let you do the honors of flexing your PI memorization abilities. I won't go too far lol 
//         let pi = 3.141_5926535_8979_323_846264_3383
//         let angle = pi * t

//         let x = WIDTH/2 + int (float length * cos angle)
//         let y = HEIGHT/2 + int (float length * sin angle)

//         //Pendlum Line
//         let line = sprintf "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"2\" />" (WIDTH/2) (HEIGHT/2) x y color_str

//         //Circle
//         let circle = sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"5\" fill=\"%s\" />" x y color_str

//         line + "\n" + circle

// //for multiple pends 
//     //| Pendulums (_, _) -> ""

// let eval (es: Exprs) : string list =
//     List.init 10 (fun i ->
//         let t = float i / 9.0
//         let svgs = es |> List.map (evalExpr t)
//         let svg_inner = System.String.Join("\n", svgs)
//         // printfn "%s" svg_inner
//         SVG_PREFIX + svg_inner + SVG_SUFFIX

//     )
        

[<EntryPoint>]

let main argv =
    if argv.Length = 0 then
        usage()
    else
        match parse argv.[0] with 
        | Some ast -> 
            let svgs = eval ast

            for i in 0 .. svgs.Length - 1 do
                let filename = sprintf "pendulum_%d.svg" i
                File.WriteAllText(filename, svgs.[i])
                //printfn "Generated %s" filename
            0
        
        | None -> 
            usage()

    // after running the project, it genrated the 10 svgs included in the folder. 
    
    