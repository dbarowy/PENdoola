module ProgramHelp

open System.IO
open ImageMagick
open FFMpegCore
open System
open System.Diagnostics

//Two step process, talked with professor about this. Basically, take the svgs, and covert them into jpgs using imageMagick
//Very rough go around number 1 just to see if it works. This works for now
let convertsvgtojpg (inputFile: string)(outputFile: string) =
    let settings = MagickReadSettings(Density = Density 96) //Says in the documentation that this is the quality? and computers are 96? no idea what is going on but I thought I needed some settings
    use image = new MagickImage (inputFile, settings)
    image.Format <- MagickFormat.Jpg
    //image.Quality <- 90u I don't really know if this makes a difference I just saw it in documentation code
    image.Write outputFile

//Then, with all of the sorted images in one place (by name), create a video with FFMpeg (read a bunch of documentation)
let createVideo (): unit=
    //from documentation, I think we just need to basically run a "process" which is just a simulated CLI
    let CLI: string = "ffmpeg"
    let arguments: string list= ["-i"; "jpgs/frame_%04d.jpg"; "pendoola.mov"]
    let p = new Process()
    p.StartInfo.FileName <- CLI
    p.StartInfo.Arguments <- System.String.Join(" ", arguments)
    p.Start() |> ignore
    p.WaitForExit()
    //Process.Start(CLI,arguments) |> Process.WaitForExit() |> ignore
    Process.Start("open", ["pendoola.mov"]) |> ignore
    
    //busy wait
    (*   let mutable keeprunning = true
    while keeprunning do
        try 
            printfn "ERROR NO NO NO: %d" p.ExitCode
            keeprunning <- false
        with
        | :? System.InvalidOperationException -> 
            printfn "wait"
            System.Threading.Thread.Sleep 500 *)


//Resets the folders of svgs and jpgs, and deletes previous ffmpeg
let deletemakeFolders () = 
        if Directory.Exists "svgs" then
            Directory.Delete("svgs", true)
            Directory.CreateDirectory "svgs" |> ignore
        if Directory.Exists "jpgs" then
            Directory.Delete("jpgs", true)
            Directory.CreateDirectory "jpgs" |> ignore        
        if File.Exists "pendoola.mov" then
            File.Delete "pendoola.mov"
