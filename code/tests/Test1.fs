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
        let input = "totalFrames = 2 pendulum blue 20 true"
        //Full svg output, for each frame (10 frames)
        let expected: string list= 
            ["<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n<rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" />\n<circle cx=\"545\" cy=\"400\" r=\"5\" fill=\"blue\" /></svg>\n";"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">\n<rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />\n<circle cx=\"544\" cy=\"406\" r=\"5\" fill=\"blue\" />\n\n<line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>\n"]

        let result = parse input
        match result with
        | Some ast ->
            Assert.AreEqual(expected,eval ast)
        | None ->
            Assert.IsTrue false