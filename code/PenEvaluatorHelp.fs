module PenEvaluatorHelp

open Combinator
open PenParser

type trail = string
type pendlist = string list

//eval
//Simplifying svg encoding for lines and strings as helper methods
let evalPen (pen: Pen) : bool =
    match pen with
    | True -> true
    | False -> false

let evalColor (c: Color) : string =
    match c with
    | Red -> "red"
    | Blue -> "blue"
    | Yellow -> "yellow"
    | Green -> "green"
    | Orange -> "orange"
    | Purple -> "purple"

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

let svgPfixSfix (WIDTH: int)(HEIGHT: int): string * string =
    let SVG_PREFIX: string = $"<svg width=\"%d{WIDTH}\" height=\"%d{HEIGHT}\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n"
    let SVG_SUFFIX: string = "</svg>\n"
    SVG_PREFIX, SVG_SUFFIX