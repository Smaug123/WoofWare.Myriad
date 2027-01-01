namespace WoofWare.Myriad.Plugins.Test

open System
open System.IO
open FsUnitTyped
open Myriad.Core
open NUnit.Framework
open WoofWare.Myriad.Plugins

/// Tests that the HttpClient generator refuses attributes which it can't honour, rather than ignoring them.
[<TestFixture>]
module TestHttpClientRejection =

    let private generate (parameter : string) : unit =
        let file = Path.GetTempFileName ()

        try
            File.WriteAllText (
                file,
                $"""namespace TestMe

[<HttpClient>]
type IApi =
    [<Get "endpoint">]
    abstract Foo : %s{parameter} * ?ct : CancellationToken -> Task<string>
"""
            )

            let generator = HttpClientGenerator () :> IMyriadGenerator

            GeneratorContext.Create (None, (fun _ -> Seq.empty), file, None, dict [])
            |> generator.Generate
            |> ignore<Output>
        finally
            File.Delete file

    [<TestCase("[<Query(\"x\", Format = \"yyyy\")>] x : DateTime", "Query")>]
    [<TestCase("[<Query(Names.X)>] x : string", "Query")>]
    [<TestCase("[<Path(\"x\", UrlEncode = false)>] x : string", "Path")>]
    [<TestCase("[<Body(BodySerializationMethod.UrlEncoded)>] x : string", "Body")>]
    let ``Arguments which we don't understand are refused`` (parameter : string, attribute : string) =
        let exc = Assert.Throws<Exception> (fun () -> generate parameter)

        exc.Message.Contains $"unrecognised arg to the %s{attribute} attribute"
        |> shouldEqual true

    [<TestCase("[<Header \"X-Foo\">] x : string", "Header")>]
    [<TestCase("[<RestEase.QueryMap>] x : Map<string, string>", "RestEase.QueryMap")>]
    [<TestCase("[<RawQueryString>] x : string", "RawQueryString")>]
    let ``Attributes which we don't support on a parameter are refused`` (parameter : string, attribute : string) =
        let exc = Assert.Throws<Exception> (fun () -> generate parameter)

        exc.Message
        |> shouldEqual $"The attribute [<%s{attribute}>] is not supported on a parameter of a method."
