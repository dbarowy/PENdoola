module PenEvaluator

open PenEvaluatorHelp
open PenParser

let evalExpr (t: float) (e: Expr) (origin: Coordinate): string * Coordinate =  
    //probably will have to add a coordinate pair in the feed to connect multiple pendulums
    //instead of adding in evalExpr for multiple pendulums, I'm just going to make functionality to change exprs before it ever runs this
    match e with
    | Pendulum (color, length, _) ->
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

        //evalPend combines evalLine and evalCircle so the eval is shortened
        let ret : string = evalPend origin.x origin.y x y (evalColor color)

        let endpoint : Coordinate = {x = x; y = y}
        ret, endpoint


//for multiple pends 
    | Pendulums (_, _, _, _) -> failwith "error"
    | Variable (_,_) -> failwith "error"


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

let evalPendTrail (es: Exprs)(coordAcc: (Coordinate list) list): string=
    //Need (Coordinate * Coordinate) list for one pendulum's all frames
    //Need ((Coordinate * Coordinate) list) list for all pendulums' all frames
    //List init creates the list for each pendulum with the coordPairs function
    let ultCoordsList : (string * (Coordinate * Coordinate) list) list = List.init (List.length es) (fun penNumber ->
        //Returns the coordinate pairs for that penNumber in a list
        match es[penNumber] with
        | Pendulum (color, _, pen) ->
            match pen with
            | True -> 
                    coordPairs penNumber coordAcc [] (evalColor color)
            | False ->
                    coordPairs penNumber coordAcc [] "none"
            // | Erase -> coordPairs penNumber coordAcc [] "white"
        | Pendulums (_, _, _, _) -> failwith "error"
        | Variable (_, _) -> failwith "error"
    )
    List.fold (fun acc indCoordsList -> acc + "\n" + foldPairs indCoordsList) "" ultCoordsList
    

//Ok, brain dump. The idea here is essentially instead of doing a List.map function on the expr list, we instead use a recursive function that goes through the expr list one by one
// that way we can pass the end coordinate from one pendulum at the specific frame to the other, so it knows where it needs to originate from. All we would need to do is change evalExpr 
//(I'm highkey just going to copy and paste another) to take in a coordinate and that would be used. But the only issue we would run into here is that the line drawing is going to be harder now
// And we'll probably be best off trying to keep it from the original calculation of the coordinates rather than just redoing it like we do now
//RETURN:
//string list: the svgs for this frame
//Coordinate list: the endpoints for pendulums in this frame
let rec allPenEval (decimalHalfPeriods: float) (es: Exprs) (originOfPen: Coordinate): (string list) * (Coordinate list) =
    match es with
    | [] -> [],[]
    | penExpr: Expr :: followingPens -> 
        //Evaluate the first expression for string and coordinate
        let svg, coord = evalExpr decimalHalfPeriods penExpr originOfPen
        //Then, call the next coordinate recursively
        let nextpenssvgs, nextpenscoords = allPenEval decimalHalfPeriods followingPens coord
        //Thus, right here we are returning the list of coordinates (endpoints) for this frame. So then we would need to find a way to succinctly use this list in combination with previous lists to draw trails.
        //I'm almost considering doing that whole evaluation outside of the eval function itself??
        svg :: nextpenssvgs , coord :: nextpenscoords

//Ok so this right here is the recursive eval function. Basically, it is taking the current frame number, and then going backwards and running the calculations again, but it's doing it all in one space?
//Then it'll return the first list, which is just the "svgs" from the original eval function, and the second will be the trail string list, which will just take the 
let rec stringMaker (frameNum: int)(halfPeriodFrames:float)(es:Exprs)(origin: Coordinate)(coordsAcc : (Coordinate list)list): pendlist * trail =
    //Base case: If we've gone all the way from the frame we want to start from back to the start, we compile the accumulator of coordinate lists into the traillist (string list)
    let decimalHalfPeriods = float frameNum /halfPeriodFrames
    let svgs, coords = allPenEval decimalHalfPeriods es origin
    //Add the current frame's coords to the coords list
    let coordsAcc2 : (Coordinate list) list = coordsAcc @ [coords]
    if frameNum = 0 then
        match coordsAcc2 with
        | head::[] ->
            let svg, _ = allPenEval decimalHalfPeriods es origin
            svg, ""
        | _ -> 
            let svg, _ = allPenEval decimalHalfPeriods es origin
            //take coordsAcc (which now has all of the coordinates for every endpoint) and then ... and boom string!!
            //Just kidding, take coordsAcc, put it through a function which makes it into a list of a list of coordinate pairs: ((Coordinate * Coordinate) list) list
            //Wherein the cpair is two ends of a line, the list of cpairs is the trail for 1 pendulum, and the list of lists is all pendulums
            svg, evalPendTrail es coordsAcc2
    else
        //get the svgs and coords for the current frame with allPenEval
        let _, trail = stringMaker (frameNum - 1) halfPeriodFrames es origin coordsAcc2
        svgs, trail

let rec exprsListCreater (es: Exprs) (exprAcc: Exprs)(settings: Variables): Exprs * Variables =
    match es with
    | [] -> exprAcc, settings
    | e :: tail -> 
        match e with
        | Pendulum (_, _, _) -> exprsListCreater tail (exprAcc @ [e]) settings
        | Pendulums (num, color, length, pen) -> 
            let listy : Exprs = List.init num (fun i ->
                Pendulum(color,length,pen)
            )
            exprsListCreater tail (exprAcc @ listy) settings
        | Variable (name, value) ->
            match name with
            | "totalFrames" -> 
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= value; halfPeriodFrames= settings.halfPeriodFrames}
                exprsListCreater tail (exprAcc) settingsNew
            | "frames" -> 
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= value; halfPeriodFrames= settings.halfPeriodFrames}
                exprsListCreater tail (exprAcc) settingsNew
            | "halfPeriodFrames" ->
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= value}
                exprsListCreater tail (exprAcc) settingsNew
            | "WIDTH" ->
                let settingsNew = {WIDTH = value; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames}
                exprsListCreater tail (exprAcc) settingsNew
            | "HEIGHT" -> 
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= value; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames}
                exprsListCreater tail (exprAcc) settingsNew
            | _ -> exprsListCreater tail (exprAcc) settings

let eval (es: Exprs) : string list =
    //Before that whole eval, it should call a function that takes the exprs, and then if there is a "pendulums" call, it adds them to the exprs list repeated
    let defaultSettings : Variables = {WIDTH = 800; HEIGHT= 800; frames= 20; halfPeriodFrames= 10}
    let esNew, settings = exprsListCreater es [] defaultSettings
    let SVG_PREFIX, SVG_SUFFIX = svgPfixSfix settings.WIDTH settings.HEIGHT
    //These variables are just determine the length of the video and how fast the pendulum moves (currently measured in period but maybe in future it is velocity?)
    let totalFrames : int = settings.frames
    let halfPeriodFrames : float = settings.halfPeriodFrames
    let origin: Coordinate = {x = settings.WIDTH/2; y = settings.HEIGHT/2}
    List.init totalFrames (fun frameNum -> //20 placeholder for total frames, or seconds * 30 
        let pends, trail = stringMaker frameNum halfPeriodFrames esNew origin []
        let svgs_all = System.String.Join("\n", pends) + trail
        SVG_PREFIX + svgs_all + SVG_SUFFIX
    
    )
