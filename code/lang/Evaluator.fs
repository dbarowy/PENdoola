module Evaluator

open EvaluatorHelp
open Parser
open AST

let evalExpr (t: float) (e: Expr) (origin: Coordinate)(settings: Variables): string * Coordinate =  
    //evalExpr evaluates 1 expr at a time, pendulums shouldn't reach it
    match e with
    | Pendulum (color, length, _) ->
        //essentially, try to figure out the angle, then multiply sin and cos values by length to find endpoint coords
        let pi = 3.14159
        
        //The logic here is to create a set of equations where π × t will go from 90° on one side to 90° on the other side, 
        //but will not continue to go over, instead it will swing back and forth. 
        // Essentially, if π × t (modded) > π, then it will do π - (π × t mod π).
        //eventually, encode stronger angle logic? especially something that includes momentum or something
        let angle : float = 
            if pi * t % (2.0 * pi) > pi then pi - pi * t % pi
            else pi * t % (2.0 * pi)

        //endpoint coordinates are just the origin point of the and length * (sin or cos)
        let x = origin.x + int (float length * cos angle)
        let y = origin.y + int (float length * sin angle)

        //get the string for the pendulum line, and the endpoint coord
        let ret : string = evalPend origin.x origin.y x y (evalColor color settings.mode)
        let endpoint : Coordinate = {x = x; y = y}

        ret, endpoint


//these should be sorted out
    | _ -> failwith "error"


//Basically just coordpairs but without a bunch of the math part
let rec coordPairs (penNumber: int)(coordAcc: ((Coordinate list)list))(acc: (Coordinate * Coordinate) list)(color: string): string * ((Coordinate * Coordinate) list) =
    //Base case, just return the accumulator
    match coordAcc with
    | [] -> color, acc
    | _ :: [] -> color ,acc
    | first :: second :: tail ->
        //If there are multiple frames left
        let pair = first[penNumber],second[penNumber]
        coordPairs penNumber ([second] @ tail) (acc @ [pair]) color

let foldPairs (penCoordPairList: string * ((Coordinate * Coordinate) list)): string =
    let color_str, coordsList = penCoordPairList
    let color_str_list = List.init (List.length coordsList) (fun i -> color_str)
    let penColorCoordPairList: (string * (Coordinate * Coordinate)) list  = List.init (List.length coordsList) (fun i -> color_str_list[i],coordsList[i])
    //let listy = List.fold (fun acc color_str coordsList -> acc + "\n" + foldPair color_str coordsList) "" color_str_list coordsList
    let listy = List.fold 
                    (fun acc penCoordPairList -> 
                        let color_str, coords = penCoordPairList
                        acc + "\n" + foldPair color_str coords) 
                    "" 
                    penColorCoordPairList
    System.String.Join("\n", listy)

let evalPendTrail (es: Exprs)(coordAcc: (Coordinate list) list)(settings: Variables): string=
    //Need (Coordinate * Coordinate) list for one pendulum's all frames
    //Need ((Coordinate * Coordinate) list) list for all pendulums' all frames
    //Also need color strong
    //List init creates the list for each pendulum with the coordPairs function
    let ultCoordsList : (string * (Coordinate * Coordinate) list) list = List.init (List.length es) (fun penNumber ->
        //Returns the coordinate pairs for that penNumber in a list with the color of the pendulum
        match es[penNumber] with
        | Pendulum (color, _, pen) ->
            match pen with
            | True -> 

                    coordPairs penNumber coordAcc [] (evalColor color settings.mode)
            | False ->
                    //it'll just draw with no color
                    coordPairs penNumber coordAcc [] "none"
            | Erase -> 
                // drawing with white should erase? or the "backgroundColor" setting
                coordPairs penNumber coordAcc [] settings.backgroundColor
        | _ -> failwith "error"
    )
    //List fold into the other list fold, foldception :)
    //Basically just folds all pend trails by going to each pen and going back in time
    List.fold (fun acc indCoordsList -> acc + "\n" + foldPairs indCoordsList) "" ultCoordsList

//Ok, brain dump. The idea here is essentially instead of doing a List.map function on the expr list, we instead use a recursive function that goes through the expr list one by one
// that way we can pass the end coordinate from one pendulum at the specific frame to the other, so it knows where it needs to originate from. All we would need to do is change evalExpr 
//(I'm highkey just going to copy and paste another) to take in a coordinate and that would be used. But the only issue we would run into here is that the line drawing is going to be harder now
// And we'll probably be best off trying to keep it from the original calculation of the coordinates rather than just redoing it like we do now
//RETURN:
//string list: the svgs for this frame
//Coordinate list: the endpoints for pendulums in this frame
let rec allPenEval (decimalHalfPeriods: float) (es: Exprs) (originOfPen: Coordinate)(settings: Variables): (string list) * (Coordinate list) =
    match es with
    | [] -> [],[]
    | penExpr: Expr :: followingPens -> 
        //Evaluate the first expression for string and coordinate
        let svg, coord = evalExpr decimalHalfPeriods penExpr originOfPen settings
        //Then, call the next coordinate recursively
        let nextpenssvgs, nextpenscoords = allPenEval decimalHalfPeriods followingPens coord settings
        //Thus, right here we are returning the list of coordinates (endpoints) for this frame. So then we would need to find a way to succinctly use this list in combination with previous lists to draw trails.
        //I'm almost considering doing that whole evaluation outside of the eval function itself??
        svg :: nextpenssvgs , coord :: nextpenscoords

//Ok so this right here is the recursive eval function. Basically, it is taking the current frame number, and then going backwards and running the calculations again, but it's doing it all in one space?
//Then it'll return the first list, which is just the "svgs" from the original eval function, and the second will be the trail string list, which will just take the 
let rec stringMaker (frameNum: int)(halfPeriodFrames:float)(es:Exprs)(origin: Coordinate)(coordsAcc : (Coordinate list)list)(settings: Variables): pendlist * trail =
    //Base case: If we've gone all the way from the frame we want to start from back to the start, we compile the accumulator of coordinate lists into the traillist (string list)
    let decimalHalfPeriods = float frameNum /halfPeriodFrames
    let svgs, coords = allPenEval decimalHalfPeriods es origin settings
    //Add the current frame's coords to the coords list
    let coordsAcc2 : (Coordinate list) list = coordsAcc @ [coords]
    if frameNum = 0 then
        match coordsAcc2 with
        | _::[] ->
            let svg, _ = allPenEval decimalHalfPeriods es origin settings
            svg, ""
        | _ -> 
            let svg, _ = allPenEval decimalHalfPeriods es origin settings
            //take coordsAcc (which now has all of the coordinates for every endpoint) and then ... and boom string!!
            //Just kidding, take coordsAcc, put it through a function which makes it into a list of a list of coordinate pairs: ((Coordinate * Coordinate) list) list
            //Wherein the cpair is two ends of a line, the list of cpairs is the trail for 1 pendulum, and the list of lists is all pendulums
            svg, evalPendTrail es coordsAcc2 settings
    else
        //get the svgs and coords for the current frame with allPenEval
        let _, trail = stringMaker (frameNum - 1) halfPeriodFrames es origin coordsAcc2 settings
        svgs, trail

let eval (es: Exprs) : string list =
    //Before we call the rest of the eval, these functions sort out settings, and clean up the Exprs list
    //So that the eval function is just evaluating a bunch of individual "pendulum" calls
    //Mode easter egg :) not really an easter egg it's just how it is
    let defaultSettings : Variables = {WIDTH = 2100; HEIGHT= 1600; frames= 100; halfPeriodFrames= 30; backgroundColor = "white"; mode = "none"}
    let esNew, settings = exprsListCreater es [] defaultSettings

    let SVG_PREFIX, SVG_BACKGROUND, SVG_SUFFIX = svgPfixSfix settings.WIDTH settings.HEIGHT settings.backgroundColor
    let origin: Coordinate = {x = settings.WIDTH/2; y = settings.HEIGHT/2}
    
    let theirgreeeatttt = List.init settings.frames (fun frameNum ->
        let pends, trail = stringMaker frameNum settings.halfPeriodFrames esNew origin [] settings
        let svgs_all = System.String.Join("\n", pends) + trail
        let SVG_Background = bgSVG settings.backgroundColor settings.mode settings.WIDTH settings.HEIGHT
        SVG_PREFIX + SVG_Background + svgs_all + SVG_SUFFIX
    )
    printfn "%A" theirgreeeatttt
    theirgreeeatttt
