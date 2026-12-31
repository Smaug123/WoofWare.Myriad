namespace WoofWare.Myriad.Plugins.Test

open System
open System.IO
open Myriad.Core
open NUnit.Framework
open FsUnitTyped
open WoofWare.Myriad.Plugins
open WoofWare.Whippet.Fantomas

/// Tests of the text which the JsonParse and JsonSerialize generators write for in-memory source.
[<TestFixture>]
module TestJsonGeneration =

    let private generators : (string * IMyriadGenerator) list =
        [
            "JsonParse", JsonParseGenerator ()
            "JsonSerialize", JsonSerializeGenerator ()
        ]

    /// Run the generator on this source, and render its output as Myriad does.
    let private generate (generator : IMyriadGenerator) (source : string) : string =
        let file = Path.GetTempFileName ()

        try
            File.WriteAllText (file, source)

            let output =
                GeneratorContext.Create (None, (fun _ -> Seq.empty), file, None, dict [])
                |> generator.Generate

            match output with
            | Output.Ast modules -> Ast.render modules |> Option.defaultValue ""
            | Output.Source source -> source
        finally
            File.Delete file

    let private recordWithAttribute (attribute : string) (fieldType : string) : string =
        $"""namespace TestMe

[<JsonParse ; JsonSerialize>]
type Foo =
    {{
        [<%s{attribute}>]
        Bar : %s{fieldType}
    }}
"""

    [<TestCase("MyJsonPropertyName \"baz\"", "int")>]
    [<TestCase("My.OtherJsonPropertyName \"baz\"", "int")>]
    [<TestCase("MyJsonExtensionData", "System.Collections.Generic.Dictionary<string, int>")>]
    [<TestCase("MyJsonNumberHandling(JsonNumberHandling.AllowReadingFromString)", "int")>]
    let ``An attribute whose name only ends like one of ours has no effect`` (attribute : string, fieldType : string) =
        for name, generator in generators do
            let actual = recordWithAttribute attribute fieldType |> generate generator

            let expected =
                recordWithAttribute "SomeOtherAttribute" fieldType |> generate generator

            (name, actual) |> shouldEqual (name, expected)

    [<TestCase("JsonPropertyName", " \"baz\"", "int")>]
    [<TestCase("System.Text.Json.Serialization.JsonPropertyName", " \"baz\"", "int")>]
    [<TestCase("JsonExtensionData", "", "System.Collections.Generic.Dictionary<string, int>")>]
    [<TestCase("JsonNumberHandling", "(JsonNumberHandling.AllowReadingFromString)", "int")>]
    let ``An attribute means the same with and without its Attribute suffix``
        (attribute : string, args : string, fieldType : string)
        =
        for name, generator in generators do
            let actual =
                recordWithAttribute $"%s{attribute}Attribute%s{args}" fieldType
                |> generate generator

            let expected =
                recordWithAttribute $"%s{attribute}%s{args}" fieldType |> generate generator

            (name, actual) |> shouldEqual (name, expected)

    [<TestCase "JsonNumberHandling">]
    [<TestCase "JsonNumberHandlingAttribute">]
    let ``Strict number handling means the same as no attribute`` (attribute : string) =
        for name, generator in generators do
            let actual =
                recordWithAttribute $"%s{attribute}(JsonNumberHandling.Strict)" "int"
                |> generate generator

            let expected = recordWithAttribute "SomeOtherAttribute" "int" |> generate generator

            (name, actual) |> shouldEqual (name, expected)
