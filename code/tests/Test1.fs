namespace codeTests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open AST
open Parser
open EvaluatorHelp
open Evaluator
open ProgramHelp
open Program

[<TestClass>]
type Test1 () =

    [<TestMethod>]
    member this.ValidProgramReturnsAnAST () =
        let input = "5 pendulums red 40 true pendulum blue 30 false"
        let expected = [Pendulums (5, Str Red, 40, True); Pendulum (Str Blue, 30, False)]
        let result = parse input
        match result with
        | Some ast ->
            Assert.AreEqual(expected,ast)
        | None ->
            Assert.IsTrue false

    [<TestMethod>]
    member this.EndToEnd1 () =
        let input = "totalFrames = 1 pendulum blue 20 true"
        //Full svg output, for each frame (10 frames)
        let expected: string list= 
            ["<svg width=\"2100\" height=\"1600\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n<rect x=\"0\" y=\"0\" width=\"2100\" height=\"1600\" fill=\"white\" /><line x1=\"1050\" y1=\"800\" x2=\"1070\" y2=\"800\" stroke=\"blue\" stroke-width=\"2\" />\n<circle cx=\"1070\" cy=\"800\" r=\"5\" fill=\"blue\" /></svg>\n"]

        let result = parse input
        match result with
        | Some ast ->
            Assert.AreEqual(expected,eval ast)
        | None ->
            Assert.IsTrue false