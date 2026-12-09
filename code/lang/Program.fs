open Parser
open Evaluator
open ProgramHelp
open System.IO

[<EntryPoint>]

let main argv =
    if argv.Length = 0 then
        usage()
    elif argv.Length > 1 then
        usage()
    else
        let program = try File.ReadAllText argv.[0] with
                      | _ -> argv[0]
        match parse program with 
        | Some ast -> 
            let svgs = eval ast
            //Delete and remake jpgs/svgs folders
            deletemakeFolders()

            //once we have the eval ast string list, we create svg files, then convert those files into jpgs, then take that whole thing and make it a video
            for i in 0 .. svgs.Length - 1 do
                let filename = sprintf "svgs/pendulum_%04d.svg" i
                File.WriteAllText(filename, svgs.[i])
                // let jpgfilename = sprintf "jpgs/frame_%04d.jpg" i
                let jpgfilename = sprintf "jpgs/frame_%04d.jpg" i
                convertsvgtojpg filename jpgfilename

            //Process.start of the video
            createVideo () |> ignore
            0
        | None -> 
            usage()
        
    
    