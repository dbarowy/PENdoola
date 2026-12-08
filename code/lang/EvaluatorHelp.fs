module EvaluatorHelp

open Combinator
open Parser
open AST
open System

type trail = string
type pendlist = string list
let rnd = Random()

let evalModes (c: Colors) (mode:string): string =
    if mode = "dance" then
        let neonColors = ["rgb(77,238,234)"; "rgb(116,238,21)"; "rgb(255,231,0)"; "rgb(240,0,255)"; "rgb(0,30,255)"]
        neonColors[rnd.Next neonColors.Length]
    else
        ""

let evalColor (c: Colors) (mode: string): string =
    match mode with
    | "none" ->
        match c with
        | Rgb (red,green,blue) ->
            sprintf "rgb (%d, %d, %d)" red green blue
        | Str (color) ->
            match color with
            | Red -> "red"
            | Blue -> "blue"
            | Yellow -> "yellow"
            | Green -> "green"
            | Orange -> "orange"
            | Purple -> "purple"
    | _ -> evalModes c mode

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
                let settingsNew = {WIDTH = settings.WIDTH; HEIGHT= settings.HEIGHT; frames= settings.frames; halfPeriodFrames= settings.halfPeriodFrames; backgroundColor = value; mode = "dance"}
                exprsListCreater tail exprAcc settingsNew
            //this is basically saying that if they declare some random variable like "popcorn = 42", it is technically valid, just a dummy
            | _ -> exprsListCreater tail exprAcc settings

let evalModes2 (c: string) (mode:string): string =
    if mode = "dance" then
        let neonColors = ["rgb(77,238,234)"; "rgb(116,238,21)"; "rgb(255,231,0)"; "rgb(240,0,255)"; "rgb(0,30,255)"]
        neonColors[rnd.Next neonColors.Length]
    else
        c

let bgSVG (bgc: string)(mode: string)(WIDTH: int)(HEIGHT: int): string = 
    match mode with
    | "none" -> bgc
    | _ -> evalBackground WIDTH HEIGHT (evalModes2 bgc mode)