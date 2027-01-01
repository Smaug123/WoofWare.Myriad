namespace WoofWare.Myriad.Plugins.Test

open System
open System.IO
open FsUnitTyped
open Myriad.Core
open NUnit.Framework
open WoofWare.Myriad.Plugins

/// Tests that the HttpClient generator refuses parameters which it can't write in the request.
[<TestFixture>]
module TestHttpClientPathParameters =

    let private generate (parameter : string) : unit =
        let file = Path.GetTempFileName ()

        try
            File.WriteAllText (
                file,
                $"""namespace TestMe

[<HttpClient>]
type IApi =
    [<Get "endpoint/{{x}}">]
    abstract Foo : %s{parameter} * ?ct : CancellationToken -> Task<string>
"""
            )

            let generator = HttpClientGenerator () :> IMyriadGenerator

            GeneratorContext.Create (None, (fun _ -> Seq.empty), file, None, dict [])
            |> generator.Generate
            |> ignore<Output>
        finally
            File.Delete file

    [<TestCase "[<Path>] ?x : int">]
    [<TestCase "[<Path>] x : int option">]
    let ``Parameters in the path must have a value`` (parameter : string) =
        let exc = Assert.Throws<Exception> (fun () -> generate parameter)
        exc.Message.Contains "A [<Path>] parameter can't be" |> shouldEqual true
