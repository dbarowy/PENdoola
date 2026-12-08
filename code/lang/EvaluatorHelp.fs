module EvaluatorHelp

open Combinator
open Parser
open AST
open System

type trail = string
type pendlist = string list
let rnd = Random()
let colorsAll: string list = ["red"; "blue"; "yellow"; "green"; "orange"; "purple"]

//Luminosity method just the grayscale stuff, yikes rough grayscale but wtv
let luminosityMethod (red: int)(green: int)(blue: int): string =
    let redNew = red |> int |> float |> fun a -> sqrt a + sqrt a * 0.30 * 4.0 + 14.0|> int
    let greenNew = green |> int |> float |> fun a -> sqrt a + sqrt a * 0.59 * 4.0 + 15.0 |> int
    let blueNew = blue |> int |> float |> fun a -> sqrt a + sqrt a * 0.11 * 4.0 + 14.0|> int
    //printfn "%d, %d, %d.   %d, %d, %d" red green blue redNew greenNew blueNew
    sprintf "rgb(%d, %d, %d)" redNew greenNew blueNew
let evalGray (c:Colors): string =
    match c with
        | Rgb (red, green, blue) -> 
            luminosityMethod red green blue
        //Not really sure where this is going but whatever
        | Str color ->
            match color with
            | Red -> luminosityMethod 255 0 0
            | Blue -> luminosityMethod 0 0 255
            | Yellow -> luminosityMethod 255 255 0
            | Green -> luminosityMethod 0 255 0
            | Orange -> luminosityMethod 255 165 0
            | Purple -> luminosityMethod 128 0 128
            | Random -> luminosityMethod (rnd.Next 255) (rnd.Next 255) (rnd.Next 255)

let evalGray2 (c:string): string =
            match c with
            | "red" -> luminosityMethod 255 0 0
            | "blue" -> luminosityMethod 0 0 255
            | "yellow" -> luminosityMethod 255 255 0
            | "green" -> luminosityMethod 0 255 0
            | "orange" -> luminosityMethod 255 165 0
            | "purple" -> luminosityMethod 128 0 128
            | "white" -> luminosityMethod 255 255 255
            | "random" -> luminosityMethod (rnd.Next 255) (rnd.Next 255) (rnd.Next 255)
            | _ -> failwith "diddy balls"

let evalModes (c: Colors) (mode:string): string =
    match mode with
    | "danceMode" ->
        let neonColors = ["rgb(77,238,234)"; "rgb(116,238,21)"; "rgb(255,231,0)"; "rgb(240,0,255)"; "rgb(0,30,255)"]
        neonColors[rnd.Next neonColors.Length]
    | "grayscaleMode" -> evalGray c
    | _ -> ""

let rec evalColor (c: Colors) (mode: string): string =
    match mode with
    | "none" ->
        match c with
        | Rgb (red,green,blue) ->
            sprintf "rgb (%d, %d, %d)" red green blue
        | Str color ->
            match color with
            | Red -> "red"
            | Blue -> "blue"
            | Yellow -> "yellow"
            | Green -> "green"
            | Orange -> "orange"
            | Purple -> "purple"
            | Random -> colorsAll[rnd.Next colorsAll.Length]
    | _ -> match evalModes c mode with
           | "" -> evalColor c "none"
           | color_str -> color_str

//Simplifying svg encoding for lines and strings as helper methods
let evalCircle (x: int)(y: int)(c: string) : string = 
    sprintf "<circle cx=\"%d\" cy=\"%d\" r=\"5\" fill=\"%s\" />" x y c

let evalLine (x1: int)(y1: int)(x2: int)(y2: int)(c: string) : string =
    sprintf "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"2\" />" x1 y1 x2 y2 c

let evalPend (x1: int)(y1: int)(x2: int)(y2: int)(c: string) : string =
    evalLine x1 y1 x2 y2 c + "\n" + evalCircle x2 y2 c

let foldPair (color: string)(pair: Coordinate * Coordinate): string =
    match color with
    | "none" -> ""
    | _ -> 
        match pair with
        | {x = x1;y = y1}, {x = x2;y = y2} -> evalLine x1 y1 x2 y2 color

let evalBackground (WIDTH: int)(HEIGHT: int)(color: string): string =
    $"<rect x=\"0\" y=\"0\" width=\"%d{WIDTH}\" height=\"%d{HEIGHT}\" fill=\"%s{color}\" />"

let svgPfixSfix (WIDTH: int)(HEIGHT: int)(backgroundColor: string): string * string * string =
    let SVG_PREFIX: string = $"<svg width=\"%d{WIDTH}\" height=\"%d{HEIGHT}\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
    let SVG_BACKGROUND: string = $"<rect x=\"0\" y=\"0\" width=\"%d{WIDTH}\" height=\"%d{HEIGHT}\" fill=\"%s{backgroundColor}\" />"
    let SVG_SUFFIX: string = "</svg>\n"
    SVG_PREFIX, SVG_BACKGROUND, SVG_SUFFIX


//current modes: dance, grayscale
let settingsEvalModes (mode: string)(value: Value)(settings: Variables): Variables =
    match value with
    | "true" -> {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = mode}
    | "false" -> if settings.mode = mode then
                    {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = "none"}
                 else
                    {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = settings.mode}
    | _ -> failwith "PLACEHOLDER"

// This function takes the ast and basically sorts it so that the returned Exprs list is clean and readable, and the Variables record is to the program's liking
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
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= int value; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = settings.mode}
                exprsListCreater tail exprAcc settingsNew
            | "frames" -> 
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= int value; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = settings.mode}
                exprsListCreater tail exprAcc settingsNew
            | "halfPeriodFrames" ->
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= int value; backgroundColor = settings.backgroundColor; mode = settings.mode}
                exprsListCreater tail exprAcc settingsNew
            | "WIDTH" ->
                let settingsNew = {WIDTH = int value; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = settings.mode}
                exprsListCreater tail exprAcc settingsNew
            | "HEIGHT" -> 
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= int value; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = settings.backgroundColor; mode = settings.mode}
                exprsListCreater tail exprAcc settingsNew
            | "backgroundColor" -> 
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = value; mode = settings.mode}
                exprsListCreater tail exprAcc settingsNew
            | "danceMode" -> 
                let settingsNew = settingsEvalModes name value settings
                exprsListCreater tail exprAcc settingsNew
            | "grayscaleMode" -> 
                let settingsNew = settingsEvalModes name value settings
                exprsListCreater tail exprAcc settingsNew
            //this is basically saying that if they declare some random variable like "popcorn = 42", it is technically valid, just a dummy
            | _ -> exprsListCreater tail exprAcc settings

let evalModes2 (c: string) (mode:string): string =
    if mode = "danceMode" then
        let neonColors = ["rgb(77,238,234)"; "rgb(116,238,21)"; "rgb(255,231,0)"; "rgb(240,0,255)"; "rgb(0,30,255)"]
        neonColors[rnd.Next neonColors.Length]
    elif mode = "grayscaleMode" then
        evalGray2 c
    else
        c

let bgSVG (bgc: string)(mode: string)(WIDTH: int)(HEIGHT: int): string = 
    match mode with
    | "none" -> evalBackground WIDTH HEIGHT bgc
    | _ -> evalBackground WIDTH HEIGHT (evalModes2 bgc mode)