namespace WoofWare.Myriad.Plugins.Test

open System
open System.Collections.Generic
open System.Globalization
open System.Text.Json
open System.Text.Json.Nodes
open ConsumePlugin
open NUnit.Framework
open FsUnitTyped

[<TestFixture>]
module TestJsonParse =
    let _canSeePastExtensionMethod = ToGetExtensionMethod.thisModuleWouldClash

    [<Test>]
    let ``Single example`` () =
        let s =
            """
{
    "a": 3, "another-thing": "hello", "hi": [6, 1], "d": {"something": "oh hi"}, "g": {},
    "e": ["something", "else"], "f": []
}
"""

        let expected =
            {
                A = 3
                B = "hello"
                C = [ 6 ; 1 ]
                D =
                    {
                        Thing = "oh hi"
                    }
                E = [| "something" ; "else" |]
                F = [||]
                G = dict []
            }

        let actual = s |> JsonNode.Parse |> JsonRecordType.jsonParse
        actual |> shouldEqual expected

    [<Test>]
    let ``Single example with explicit null`` () =
        let s =
            """
{
    "a": 3, "another-thing": "hello", "hi": [6, 1], "d": {"something": "oh hi"}, "g": {"hi": null},
    "e": ["something", "else"], "f": []
}
"""

        let expected =
            {
                A = 3
                B = "hello"
                C = [ 6 ; 1 ]
                D =
                    {
                        Thing = "oh hi"
                    }
                E = [| "something" ; "else" |]
                F = [||]
                G = dict [ "hi", Nullable () ]
            }

        let actual = s |> JsonNode.Parse |> JsonRecordType.jsonParse
        actual |> shouldEqual expected

    [<Test>]
    let ``Single example, nullable provided`` () =
        let s =
            """
{
    "a": 3, "another-thing": "hello", "hi": [6, 1], "d": {"something": "oh hi"}, "g": {"hi": 3},
    "e": ["something", "else"], "f": []
}
"""

        let expected =
            {
                A = 3
                B = "hello"
                C = [ 6 ; 1 ]
                D =
                    {
                        Thing = "oh hi"
                    }
                E = [| "something" ; "else" |]
                F = [||]
                G = dict [ "hi", Nullable 3 ]
            }

        let actual = s |> JsonNode.Parse |> JsonRecordType.jsonParse
        actual |> shouldEqual expected

    [<Test>]
    let ``Inner example`` () =
        let s =
            """{
    "something": "oh hi"
}"""

        let expected =
            {
                Thing = "oh hi"
            }

        let actual = s |> JsonNode.Parse |> InnerType.jsonParse
        actual |> shouldEqual expected

    [<TestCase("thing", SomeEnum.Thing)>]
    [<TestCase("Thing", SomeEnum.Thing)>]
    [<TestCase("THING", SomeEnum.Thing)>]
    [<TestCase("blah", SomeEnum.Blah)>]
    [<TestCase("Blah", SomeEnum.Blah)>]
    [<TestCase("BLAH", SomeEnum.Blah)>]
    let ``Can deserialise enum`` (str : string, expected : SomeEnum) =
        sprintf "\"%s\"" str
        |> JsonNode.Parse
        |> SomeEnum.jsonParse
        |> shouldEqual expected

    [<Test>]
    let ``A string which is not a case of an enum is quoted in the error message`` () =
        let exc =
            Assert.Throws<exn> (fun () -> JsonNode.Parse "\"100% wrong\"" |> SomeEnum.jsonParse |> ignore<SomeEnum>)

        exc.Message |> shouldEqual "Unrecognised value for enum: 100% wrong"

    [<Test>]
    [<NonParallelizable>]
    let ``Bigints are parsed in the invariant culture`` () =
        let currentCulture = CultureInfo.CurrentCulture
        let desiredCulture = CultureInfo.CreateSpecificCulture "for-test"
        desiredCulture.NumberFormat.NegativeSign <- "!"

        CultureInfo.CurrentCulture <- desiredCulture

        try
            """{"bigNum": -3}"""
            |> JsonNode.Parse
            |> ContainsABigInt.jsonParse
            |> _.BigNum
            |> shouldEqual (bigint -3)
        finally
            CultureInfo.CurrentCulture <- currentCulture

    [<Test>]
    [<NonParallelizable>]
    let ``Dates, and numbers in strings, mean the same in every culture`` () =
        let json =
            """{
    "date": "2024-07-01",
    "time": "2024-07-01T17:54:00",
    "offset": "2024-07-01T17:54:00+01:00",
    "float": "1.5",
    "decimal": "-2.25",
    "negative": "-3",
    "flag": "true"
}"""

        let expected =
            {
                Date = DateOnly (2024, 7, 1)
                Time = DateTime (2024, 7, 1, 17, 54, 0)
                Offset = DateTimeOffset (2024, 7, 1, 17, 54, 0, TimeSpan.FromHours 1.0)
                Float = 1.5
                Decimal = -2.25m
                Negative = -3
                Flag = true
            }

        // The machine might have no data for any culture, so make one that differs from the invariant culture.
        let artificial = CultureInfo.InvariantCulture.Clone () :?> CultureInfo
        artificial.NumberFormat.NegativeSign <- "!"
        artificial.NumberFormat.NumberDecimalSeparator <- ","
        artificial.NumberFormat.NumberGroupSeparator <- "."

        let currentCulture = CultureInfo.CurrentCulture

        try
            Array.append [| artificial |] (CultureInfo.GetCultures CultureTypes.AllCultures)
            |> Array.filter (fun culture ->
                CultureInfo.CurrentCulture <- culture

                try
                    JsonNode.Parse json |> CultureSensitive.jsonParse <> expected
                with :? FormatException ->
                    true
            )
            |> Array.map (fun culture -> culture.Name)
            |> shouldBeEmpty
        finally
            CultureInfo.CurrentCulture <- currentCulture

    [<TestCase(false, false)>]
    [<TestCase(false, true)>]
    [<TestCase(true, false)>]
    [<TestCase(true, true)>]
    let ``JsonNumberHandling lets the same strings through as System.Text.Json does`` (strict : bool, lenient : bool) =
        // Each flag says whether to write that field's number as a string.
        let number (asString : bool) (n : int) : string =
            if asString then $"\"%i{n}\"" else $"%i{n}"

        let json = $"""{{"strict": %s{number strict 3}, "lenient": %s{number lenient 4}}}"""

        let tryParse (parse : string -> ContainsNumberHandling) : ContainsNumberHandling option =
            try
                parse json |> Some
            with
            | :? InvalidOperationException
            | :? JsonException -> None

        let options =
            JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

        let expected =
            tryParse (fun s -> JsonSerializer.Deserialize<ContainsNumberHandling> (s, options))

        expected.IsSome |> shouldEqual (not strict)

        tryParse (JsonNode.Parse >> ContainsNumberHandling.jsonParse)
        |> shouldEqual expected

    [<TestCase "none">]
    [<TestCase "short">]
    [<TestCase "full">]
    [<TestCase "three">]
    [<TestCase "constant">]
    [<TestCase "enum">]
    [<TestCase "typed">]
    [<TestCase "onlyWrites">]
    let ``A combination of JsonNumberHandling flags means the same as in System.Text.Json`` (fieldInQuotes : string) =
        let json =
            [ "short" ; "full" ; "three" ; "constant" ; "enum" ; "typed" ; "onlyWrites" ]
            |> List.mapi (fun i field ->
                if field = fieldInQuotes then
                    $"\"%s{field}\": \"%i{i}\""
                else
                    $"\"%s{field}\": %i{i}"
            )
            |> String.concat ", "
            |> fun fields -> $"{{%s{fields}}}"

        let tryParse (parse : string -> CombinedNumberHandling) : CombinedNumberHandling option =
            try
                parse json |> Some
            with
            | :? InvalidOperationException
            | :? JsonException -> None

        let options =
            JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

        let expected =
            tryParse (fun s -> JsonSerializer.Deserialize<CombinedNumberHandling> (s, options))

        expected.IsSome |> shouldEqual (fieldInQuotes <> "onlyWrites")

        tryParse (JsonNode.Parse >> CombinedNumberHandling.jsonParse)
        |> shouldEqual expected
