open Combinator
open PenParser
open PenEvaluator
open System.IO
        

[<EntryPoint>]

let main argv =
    if argv.Length = 0 then
        usage()
    else
        match parse argv.[0] with 
        | Some ast -> 
            let svgs = eval ast

            for i in 0 .. svgs.Length - 1 do
                let filename = sprintf "pendulum_%d.svg" i
                File.WriteAllText(filename, svgs.[i])
                //printfn "Generated %s" filename
            0
        
        | None -> 
            usage()

    // after running the project, it genrated the 10 svgs included in the folder. 
    
    