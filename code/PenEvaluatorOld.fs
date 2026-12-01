module PenEvaluator

open PenEvaluatorHelp
open Combinator
open PenParser

// SVG stuff
let WIDTH = 400
let HEIGHT = 400
let SVG_PREFIX = "<svg width=\"400\" height=\"400\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
let SVG_SUFFIX = "</svg>\n"


(*let evalExpr (t: float) (e: Expr) : string * Coordinate =  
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
        ret, endpoint*)

let evalExpr2 (t: float) (e: Expr) (origin: Coordinate): string * Coordinate =  
    //probably will have to add a coordinate pair in the feed to connect multiple pendulums
    match e with
    | Pendulum (color, length, pen) ->
        let color_str = evalColor color
        
        //The logic here is to create a set of equations where π × t will go from 90° on one side to 90° on the other side, 
        //but will not continue to go over, instead it will swing back and forth. 
        // Essentially, if π × t (modded) > π, then it will do π - (π × t mod π).
        let pi = 3.141_5926535_8979_323_846264_3383
        //eventually, encode stronger angle logic? especially something that includes momentum or something
        let angle : float = 
            if pi * t % (2.0 * pi) > pi then pi - pi * t % pi
            else pi * t % (2.0 * pi)

        //For future multi-pendulum systems, we're going to need to change width/2 and height/2 for changeable variables. IMPLEMENTED HERE
        let x = origin.x + int (float length * cos angle)
        let y = origin.y + int (float length * sin angle)
        //let x = prevPendX + int (float length * cos angle)
        //let y = prevPendY + int (float length * cos angle)

        //Pendlum Line || future note: will have to switch ot WIDTH/2 and HEIGHT/2 for changeable variables. IMPLEMENTED HERE
        //evalPend combines evalLine and evalCircle so the eval is shortened
        let ret : string = evalPend origin.x origin.y x y color_str
        //let ret : string = evalPend prevPendX prevPendX x y color_str

        let endpoint : Coordinate = {x = x; y = y}
        ret, endpoint


//for multiple pends 
    //| Pendulums (_, _) -> ""


//Takes a tuple of coordinates and color and makes line? Function for list fold
//50% of this work is just done by evalHelp2
(*let rec coordPairs (es: Exprs)(frameNum: int)(penNumber: int)(acc: (Coordinate * Coordinate) list)(halfPeriodFrames: float): (Coordinate * Coordinate) list =
    //Base case, just return the accumulator
    if frameNum = 0 then acc
    //Recursive step
    else
        let t1 = float frameNum / halfPeriodFrames
        let t2 = float (frameNum-1) / halfPeriodFrames
        let svgs, coords = List.unzip (es |> List.map (evalExpr t1))
        let svg2, coords2 = List.unzip (es |> List.map (evalExpr t2))
        let x: Coordinate * Coordinate = coords[penNumber], coords2[penNumber]

        //Recursively call the function
        let reccall : (Coordinate * Coordinate) list = coordPairs es (frameNum-1) penNumber acc halfPeriodFrames

        //After recursive call is done, add the recursive called list, and then coordinate pair pair from this call and send it all up
        acc @ reccall @ [x]

let evalPendTrail (es: Exprs)(frameNum: int)(halfPeriodFrames: float)(penNumber: int): string =
    //This is just calling and storing the function which creates the list of coordinate pairs
    let pairs : (Coordinate * Coordinate) list = coordPairs es frameNum penNumber [] halfPeriodFrames
    match es[penNumber] with
    | Pendulum(color,length,pen) ->
        //Different colors! and pen if
        if evalPen pen then
            let foldPair2 = foldPair (evalColor color)
            //Takes the list of coordinate pairs and folds it into a single string to be printed
            List.fold (fun acc cpair -> acc + "\n" + foldPair2 cpair) "" pairs
        else ""*)

//Basically just coordpairs but without a bunch of the math part
let rec coordPairs2 (penNumber: int)(coordAcc: ((Coordinate list)list))(acc: (Coordinate * Coordinate) list)(color: string): string *((Coordinate * Coordinate) list) =
    //Base case, just return the accumulator
    match coordAcc with
    | [] -> color, acc
    | nothingburger::[] -> color ,acc
    | first :: second :: tail ->
        //If there are multiple coordinates left
        let pair = first[penNumber],second[penNumber]
        coordPairs2 penNumber ([second] @ tail) (acc @ [pair]) color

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

let evalPendTrail2 (es: Exprs)(coordAcc: (Coordinate list) list): string=
    //Need (Coordinate * Coordinate) list for one pendulum's all frames
    //Need ((Coordinate * Coordinate) list) list for all pendulums' all frames
    let length = List.length es
    //List init creates the list for each pendulum with the coordPairs2 function
    let ultCoordsList : (string * (Coordinate * Coordinate) list) list = List.init length (fun penNumber ->
        //Returns the coordinate pairs for that penNumber in a list
        match es[penNumber] with
        | Pendulum (color, length, pen) ->
            match pen with
            | True -> 
                    let color_str = evalColor color
                    coordPairs2 penNumber coordAcc [] color_str
            | False ->
                    let color_str = "none"
                    coordPairs2 penNumber coordAcc [] color_str
    )
    List.fold (fun acc indCoordsList -> acc + "\n" + foldPairs indCoordsList) "" ultCoordsList
    

//Ok, brain dump. The idea here is essentially instead of doing a List.map function on the expr list, we instead use a recursive function that goes through the expr list one by one
// that way we can pass the end coordinate from one pendulum at the specific frame to the other, so it knows where it needs to originate from. All we would need to do is change evalExpr 
//(I'm highkey just going to copy and paste another) to take in a coordinate and that would be used. But the only issue we would run into here is that the line drawing is going to be harder now
// And we'll probably be best off trying to keep it from the original calculation of the coordinates rather than just redoing it like we do now
//RETURN:
//string list: the svgs for this frame
//Coordinate list: the endpoints for pendulums in this frame
let rec evalHelp (decimalHalfPeriods: float) (es: Exprs) (originOfPen: Coordinate): (string list) * (Coordinate list) =
    match es with
    | [] -> [],[]
    | e: Expr :: tail -> 
        //Evaluate the first expression for string and coordinate
        let ret, coord = evalExpr2 decimalHalfPeriods e originOfPen
        //Then, call the next coordinate recursively
        let nextpenssvg, nextpenscoords = evalHelp decimalHalfPeriods tail coord
        //Thus, right here we are returning the list of coordinates (endpoints) for this frame. So then we would need to find a way to succinctly use this list in combination with previous lists to draw trails.
        //I'm almost considering doing that whole evaluation outside of the eval function itself??
        [ret] @ nextpenssvg , [coord] @ nextpenscoords

//Ok so this right here is the recursive eval function. Basically, it is taking the current frame number, and then going backwards and running the calculations again, but it's doing it all in one space?
//Then it'll return the first list, which is just the "svgs" from the original eval function, and the second will be the trail string list, which will just take the 
let rec evalHelp2 (frameNum: int)(halfPeriodFrames:float)(es:Exprs)(origin: Coordinate)(coordsAcc : (Coordinate list)list): pendlist * trail =
    //Base case: If we've gone all the way from the frame we want to start from back to the start, we compile the accumulator of coordinate lists into the traillist (string list)
    let decimalHalfPeriods = float frameNum /halfPeriodFrames
    if frameNum = 0 then
        match coordsAcc with
        | [] ->
            let svg, coords = evalHelp decimalHalfPeriods es origin
            svg, ""
        | _ -> 
            let svg, coords = evalHelp decimalHalfPeriods es origin
            //take coordsAcc (which now has all of the coordinates for every endpoint) and then ... and boom string!!
            //Just kidding, take coordsAcc, put it through a function which makes it into a list of a list of coordinate pairs: ((Coordinate * Coordinate) list) list
            //Wherein the cpair is two ends of a line, the list of cpairs is the trail for 1 pendulum, and the list of lists is all pendulums

            svg, evalPendTrail2 es coordsAcc
    else
        //get the svgs and coords for the current frame with evalHelp
        let svgs, coords = evalHelp decimalHalfPeriods es origin
        //Add the current frame's coords to the coords list
        let coordsAcc2 : (Coordinate list) list = coordsAcc @ [coords]
        let nully, trail = evalHelp2 (frameNum - 1)(halfPeriodFrames)(es)(origin)(coordsAcc2)
        svgs, trail


let eval (es: Exprs) : string list =
    //These variables are just determine the length of the video and how fast the pendulum moves (currently measured in period but maybe in future it is velocity?)
    let totalFrames : int = 20
    let halfPeriodFrames : float = 10
    let origin: Coordinate = {x = WIDTH/2; y = HEIGHT/2}
    List.init totalFrames (fun frameNum -> //20 placeholder for total frames, or seconds * 30 
        let pends, trail = evalHelp2 frameNum halfPeriodFrames es origin []
        let svgs_all = System.String.Join("\n", pends) + trail
        SVG_PREFIX + svgs_all + SVG_SUFFIX
    
    )
(*        
let evalOld (es: Exprs) : string list =
    let totalFrames : int = 20
    let halfPeriodFrames : float = 10
    let origin: Coordinate = {x = WIDTH/2; y = HEIGHT/2}
    List.init totalFrames (fun frameNum -> //20 placeholder for total frames, or seconds * 30 
        let decimalHalfPeriods = float frameNum / halfPeriodFrames //4.0 placeholder for 1/2 period in frames
       
        // svgs in this case is the strings of all pendulums, but when we are making the trails we will have to go pendulum by pendulum
        //Need to phase out this line below
        let svgs, coords = List.unzip (es |> List.map (evalExpr decimalHalfPeriods))
        //svgs2 = svg strings for all pendulums at this frame
        //coords2 = coordinates for the endpoint of all pendulums at this frame
        let svgs2, coords2 = evalHelp decimalHalfPeriods es origin // right now has the functionality for just the line themselves but not the trail
        //Join together the string list into one long string
        let svg_inner = System.String.Join("\n", svgs2)
       
        
        //Realistically wouldn't have to do this maybe if we got a list of coordinates for all frames up to that point, and that is where the issue comes in
        //Because right now my solution is to go back and do the math again, but that loses the whole functionality of being connected to another pendulum

        //repeat is a curried function for evaluating the pendulum trails where it just needs the pendulum number
        let repeat = evalPendTrail es frameNum halfPeriodFrames

        if frameNum>0 then
            //repeat function checks if pen is true for each pendulum
            
            //List.init of size of the amount of pendulums and their coordinates
            let penList = List.init coords.Length id
            
            //Folds the coords by frame of each Pendulum, and puts it all into 1 (so we can have multiple pendulums)
            let trail : string = List.fold (fun acc penNumber -> acc + "\n" + repeat penNumber ) "" penList
            
            //Take the completed string and then put it into the return string to generate the svg
            SVG_PREFIX + svg_inner + trail + SVG_SUFFIX
        else
            //This is essentially just the case for the first frame where there is no trail, 
            //lowkey don't even need it? But it makes the logic easier in such a way where you 
            //don't get stuck in the awkward position of having to not look backward
            SVG_PREFIX + svg_inner + SVG_SUFFIX
    )
        *)