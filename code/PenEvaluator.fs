module PenEvaluator

open Combinator
open PenParser

// SVG stuff
let WIDTH = 400
let HEIGHT = 400
let SVG_PREFIX = "<svg width=\"400\" height=\"400\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
let SVG_SUFFIX = "</svg>\n"

//eval
//Simplifying svg encoding for lines and strings as helper methods
let evalCircle (x: int)(y: int)(c: string) : string = 
    sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"5\" fill=\"%s\" />" x y c

let evalLine (x1: int)(y1: int)(x2: int)(y2: int)(c: string) : string =
    sprintf "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"2\" />" x1 y1 x2 y2 c

let evalPend (x1: int)(y1: int)(x2: int)(y2: int)(c: string) : string =
    evalLine x1 y1 x2 y2 c + "\n" + evalCircle x2 y2 c

let foldPair (pair: Coordinate * Coordinate): string =
    match pair with
    | {x = x1;y = y1}, {x = x2;y = y2} -> evalLine x1 y1 x2 y2 "red"

let evalColor (c: Color) : string =
    match c with
    | Red -> "rgb(255,0,0)"
    | Blue -> "rgb(0,0,255)"
    // | Yellow -> "rgb(242, 255, 0)"
    // | Green -> "rgb(0,255,0)"
    // | Orange -> "rgb(0,255,0)"
    // | Purple -> "rgb(73, 0, 157)"


let evalExpr (t: float) (e: Expr) : string * Coordinate =  
    //probably will have to add a coordinate pair in the feed to connect multiple pendulums
    match e with
    | Pendulum (color, length, pen) ->
        let color_str = 
            match color with
            | Red -> "red"
            | Blue -> "blue"
        
        //The logic here is to create a set of equations where π × t will go from 90° on one side to 90° on the other side, 
        //but will not continue to go over, instead it will swing back and forth. 
        // Essentially, if π × t (modded) > π, then it will do π - (π × t mod π).
        let pi = 3.141_5926535_8979_323_846264_3383
        //eventually, encode stronger angle logic?
        let angle : float = 
            if pi * t % (2.0 * pi) > pi then pi - pi * t % pi
            else pi * t % (2.0 * pi)

        //For future multi-pendulum systems, we're going to need to change width/2 and height/2 for changeable variables. 
        let x = WIDTH/2 + int (float length * cos angle)
        let y = HEIGHT/2 + int (float length * sin angle)
        //let x = prevPendX + int (float length * cos angle)
        //let y = prevPendY + int (float length * cos angle)

        //Pendlum Line || future note: will have to switch ot WIDTH/2 and HEIGHT/2 for changeable variables
        //evalPend combines evalLine and evalCircle so the eval is shortened
        let ret : string = evalPend (WIDTH/2) (HEIGHT/2) x y color_str
        //let ret : string = evalPend prevPendX prevPendX x y color_str

        let endpoint : Coordinate = {x = x; y = y}
        ret, endpoint


//for multiple pends 
    //| Pendulums (_, _) -> ""

// let eval (es: Exprs) : string list =
//     List.init 10 (fun i ->
//         let t = float i / 9.0
//         let svgs = es |> List.map (evalExpr t)
//         let svg_inner = System.String.Join("\n", svgs)
//         SVG_PREFIX + svg_inner + SVG_SUFFIX
//         //we will need a string of lines that stay on the screen, I'm thinking we have a string that we build with each iteration
//         //So maybe we have constant x coord, y coord, and string which can be appended to make that line, 
//         //this will also probably be helpful later to connect lines??

//Takes a tuple of coordinates and color and makes line? Function for list fold
let coordPairs (es: Exprs)(i: int)(penNumber: int)(acc: Coordinate * Coordinate list): Coordinate * Coordinate list =

    let svgs, coords = List.unzip (es |> List.map (evalExpr i))
    let x: Coordinate = {x=0;y=0}
    acc
        

let eval (es: Exprs) : string list =
    List.init 20 (fun i -> //20 placeholder for total frames, or seconds * 30 
        let t = float i / 4.0 //4.0 placeholder for 1/2 period in frames
        // let svgs = es |> List.map (evalExpr t)
        let svgs, coords = List.unzip (es |> List.map (evalExpr t))
        let svg_inner = System.String.Join("\n", svgs)
        if i>0 then
            //Pendulum by pendulum (check if draw = true [later])
            //Get list of coordinate pairs for pendulum
            let pairs : (Coordinate * Coordinate) list = [ {x=1;y=1}, {x=1;y=1} ]
            //Fold coordinate pairs into single trail string
            let trail : string = List.fold (fun acc cc -> acc + "\n" + foldPair cc) "" pairs
            // evalTrail()
            SVG_PREFIX + svg_inner + trail + SVG_SUFFIX
        else
            SVG_PREFIX + svg_inner + SVG_SUFFIX

        //we will need a string of lines that stay on the screen, I'm thinking we have a string that we build with each iteration
        //So maybe we have constant x coord, y coord, and string which can be appended to make that line, 
        //this will also probably be helpful later to connect lines??
        
        
        // let svg_inner_plus_trail = svg_inner + trail
    )
        