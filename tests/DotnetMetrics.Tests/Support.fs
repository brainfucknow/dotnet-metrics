module DotnetMetrics.Tests.Support

open System.IO
open DotnetMetrics

let unitNamed name (file: FileMetrics) =
    file.Functions |> List.find (fun f -> f.SimpleName = name)

let csharp (source: string) = Core.analyzeSource "Sample.cs" source
let fsharp (source: string) = Core.analyzeSource "Sample.fs" source

/// A temporary directory with the given files, removed when disposed.
type TempTree (files: (string * string) list) =
    let root = Path.Combine (Path.GetTempPath (), "dotnet-metrics-" + string (System.Guid.NewGuid ()))
    do
        for rel, text in files do
            let path = Path.Combine (root, rel)
            Directory.CreateDirectory (Path.GetDirectoryName path) |> ignore
            File.WriteAllText (path, text)
    member _.Root = root
    interface System.IDisposable with
        member _.Dispose () = if Directory.Exists root then Directory.Delete (root, true)
