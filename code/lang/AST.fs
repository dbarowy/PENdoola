module AST

//These are all of the type definitions that are present in the AST

//The "settings" that the user can change with variable declarations
type Variables = {WIDTH: int; HEIGHT: int; frames: int; halfPeriodFrames: int; backgroundColor: string; mode: string}
//ast

type Char = char
type Num = int
type Name = string
type Value = string

type Color =
| Red
| Blue
| Yellow
| Green
| Orange
| Purple
| Random

type Pen =
| True
| False
| Erase

type Colors = 
| Rgb of Num * Num * Num
| Str of Color

type Expr =
| Pendulum of Colors * Num * Pen
| Pendulums of Num * Colors * Num * Pen
| Variable of Name * Value

type Exprs = Expr List