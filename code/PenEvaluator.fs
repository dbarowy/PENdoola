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
let evalPen (pen: Pen) : bool =
    match pen with
    | True -> true
    | False -> false

let evalCircle (x: int)(y: int)(c: string) : string = 
    sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"5\" fill=\"%s\" />" x y c

let evalLine (x1: int)(y1: int)(x2: int)(y2: int)(c: string) : string =
    sprintf "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"2\" />" x1 y1 x2 y2 c

let evalPend (x1: int)(y1: int)(x2: int)(y2: int)(c: string) : string =
    evalLine x1 y1 x2 y2 c + "\n" + evalCircle x2 y2 c

let foldPair (color: string)(pair: Coordinate * Coordinate): string =
    match pair with
    | {x = x1;y = y1}, {x = x2;y = y2} -> evalLine x1 y1 x2 y2 color

let evalColor (c: Color) : string =
    match c with
    | Red -> "red"
    | Blue -> "blue"
    // | Yellow -> "yellow"
    // | Green -> "green"
    // | Orange -> "orange"
    // | Purple -> "purple"


let evalExpr (t: float) (e: Expr) : string * Coordinate =  
    //probably will have to add a coordinate pair in the feed to connect multiple pendulums
    match e with
    | Pendulum (color, length, pen) ->
        let color_str = evalColor color
        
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


//Takes a tuple of coordinates and color and makes line? Function for list fold
let rec coordPairs (es: Exprs)(i: int)(penNumber: int)(acc: (Coordinate * Coordinate) list)(halfPeriodFrames: float): (Coordinate * Coordinate) list =
    //Base case, just return the accumulator
    if i = 0 then acc
    //Recursive step
    else
        let t1 = float i / halfPeriodFrames
        let t2 = float (i-1) / halfPeriodFrames
        let svgs, coords = List.unzip (es |> List.map (evalExpr t1))
        let svg2, coords2 = List.unzip (es |> List.map (evalExpr t2))
        let x: Coordinate * Coordinate = coords[penNumber], coords2[penNumber]

        //Recursively call the function
        let reccall : (Coordinate * Coordinate) list = coordPairs es (i-1) penNumber acc halfPeriodFrames

        //After recursive call is done, add the recursive called list, and then coordinate pair pair from this call and send it all up
        acc @ reccall @ [x]

let evalPendTrail (es: Exprs)(i: int)(halfPeriodFrames: float)(penNumber: int): string =
    //This is just calling and storing the function which creates the list of coordinate pairs
    let pairs : (Coordinate * Coordinate) list = coordPairs es i penNumber [] halfPeriodFrames
    match es[penNumber] with
    | Pendulum(color,length,pen) ->
        //Different colors! and pen if
        if evalPen pen then
            let foldPair2 = foldPair (evalColor color)
            //Takes the list of coordinate pairs and folds it into a single string to be printed
            List.fold (fun acc cpair -> acc + "\n" + foldPair2 cpair) "" pairs
        else ""

let eval (es: Exprs) : string list =
    let totalFrames : int = 20
    let halfPeriodFrames : float = 10
    List.init totalFrames (fun i -> //20 placeholder for total frames, or seconds * 30 
        let t = float i / halfPeriodFrames //4.0 placeholder for 1/2 period in frames
        // svgs in this case is the strings of all pendulums, but when we are making the trails we will have to go pendulum by pendulum
        let svgs, coords = List.unzip (es |> List.map (evalExpr t))
        let svg_inner = System.String.Join("\n", svgs)
        let repeat = evalPendTrail es i halfPeriodFrames
        if i>0 then
            //Pendulum by pendulum (check if draw = true [later])
            
            //List.init of size of the amount of pendulums
            let penList = List.init coords.Length id
            
            //Folds the evaluation of each Pendulum, and puts it all into 1 (so we can have multiple pendulums)
            let trail : string = List.fold (fun acc penNumber -> acc + "\n" + repeat penNumber ) "" penList
            
            //Take the completed string and then put it into the return string to generate the svg
            SVG_PREFIX + svg_inner + trail + SVG_SUFFIX
        else
            //This is essentially just the case for the first frame where there is no trail, 
            //lowkey don't even need it? But it makes the logic easier in such a way where you 
            //don't get stuck in the awkward position of having to not look backward
            SVG_PREFIX + svg_inner + SVG_SUFFIX
    )
        