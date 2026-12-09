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
        let input = "totalFrames = 10 pendulum blue 20 true"
        //Full svg output, for each frame (10 frames)
        let expected: string = 
            [\"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"545\" cy=\"400\" r=\"5\" fill=\"blue\" /></svg>
            ";
            "<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"544\" cy=\"406\" r=\"5\" fill=\"blue\" />

            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"541\" cy=\"411\" r=\"5\" fill=\"blue\" />

            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"536\" cy=\"416\" r=\"5\" fill=\"blue\" />

            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"531\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"531\" cy=\"419\" r=\"5\" fill=\"blue\" />

            <line x1=\"531\" y1=\"419\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"525\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"525\" cy=\"419\" r=\"5\" fill=\"blue\" />

            <line x1=\"525\" y1=\"419\" x2=\"531\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"531\" y1=\"419\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"519\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"519\" cy=\"419\" r=\"5\" fill=\"blue\" />

            <line x1=\"519\" y1=\"419\" x2=\"525\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"525\" y1=\"419\" x2=\"531\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"531\" y1=\"419\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"514\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"514\" cy=\"416\" r=\"5\" fill=\"blue\" />

            <line x1=\"514\" y1=\"416\" x2=\"519\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"519\" y1=\"419\" x2=\"525\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"525\" y1=\"419\" x2=\"531\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"531\" y1=\"419\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"509\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"509\" cy=\"411\" r=\"5\" fill=\"blue\" />

            <line x1=\"509\" y1=\"411\" x2=\"514\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"514\" y1=\"416\" x2=\"519\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"519\" y1=\"419\" x2=\"525\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"525\" y1=\"419\" x2=\"531\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"531\" y1=\"419\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            ";
            \"<svg width=\"1050\" height=\"800\" xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\">
            <rect x=\"0\" y=\"0\" width=\"1050\" height=\"800\" fill=\"white\" /><line x1=\"525\" y1=\"400\" x2=\"506\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <circle cx=\"506\" cy=\"406\" r=\"5\" fill=\"blue\" />

            <line x1=\"506\" y1=\"406\" x2=\"509\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"509\" y1=\"411\" x2=\"514\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"514\" y1=\"416\" x2=\"519\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"519\" y1=\"419\" x2=\"525\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"525\" y1=\"419\" x2=\"531\" y2=\"419\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"531\" y1=\"419\" x2=\"536\" y2=\"416\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"536\" y1=\"416\" x2=\"541\" y2=\"411\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"541\" y1=\"411\" x2=\"544\" y2=\"406\" stroke=\"blue\" stroke-width=\"2\" />
            <line x1=\"544\" y1=\"406\" x2=\"545\" y2=\"400\" stroke=\"blue\" stroke-width=\"2\" /></svg>
            \"]
        let result = parse input
        match result with
        | Some ast ->
            Assert.AreEqual(expected,eval ast)
        | None ->
            Assert.IsTrue false