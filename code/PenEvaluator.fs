module PenEvaluator

open Combinator
open PenParser

// SVG stuff
let WIDTH = 400
let HEIGHT = 400
let SVG_PREFIX = "<svg width=\"400\" height=\"400\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
let SVG_SUFFIX = "</svg>\n"

//eval

let evalColor (c: Color) : string =
    match c with
    | Red -> "rgb(255,0,0)"
    | Blue -> "rgb(0,0,255)"
    // | Yellow -> "rgb(242, 255, 0)"
    // | Green -> "rgb(0,255,0)"
    // | Orange -> "rgb(0,255,0)"
    // | Purple -> "rgb(73, 0, 157)"


let evalExpr (t: float) (e: Expr) : string = 
    //printfn "%o" e
    match e with
    | Pendulum (color, length, pen) ->
        let color_str = 
            match color with
            | Red -> "red"
            | Blue -> "blue"
        
        //Billy, I'll let you do the honors of flexing your PI memorization abilities. I won't go too far lol 
        let pi = 3.141_5926535_8979_323_846264_3383
        let angle = pi * t

        let x = WIDTH/2 + int (float length * cos angle)
        let y = HEIGHT/2 + int (float length * sin angle)

        //Pendlum Line
        let line = sprintf "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"2\" />" (WIDTH/2) (HEIGHT/2) x y color_str

        //Circle
        let circle = sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"5\" fill=\"%s\" />" x y color_str

        line + "\n" + circle

//for multiple pends 
    //| Pendulums (_, _) -> ""

let eval (es: Exprs) : string list =
    let path : string = ""
    let x = 0
    let y = 0
    List.init 10 (fun i ->
        let t = float i / 9.0
        let svgs = es |> List.map (evalExpr t)
        let svg_inner = System.String.Join("\n", svgs)
        printfn "%s" svg_inner
        SVG_PREFIX + svg_inner + SVG_SUFFIX
        //we will need a string of lines that stay on the screen, I'm thinking we have a string that we build with each iteration
        //So maybe we have constant x coord, y coord, and string which can be appended to make that line, 
        //this will also probably be helpful later to connect lines??
        
    )
        