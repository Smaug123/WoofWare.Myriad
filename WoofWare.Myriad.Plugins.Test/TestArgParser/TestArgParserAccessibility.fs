namespace WoofWare.Myriad.Plugins.Test

open NUnit.Framework
open FsUnitTyped
open ConsumePlugin

[<TestFixture>]
module TestArgParserAccessibility =

    let private noEnv (_ : string) : string option = None

    [<Test>]
    let ``Internal types can have parsers`` () =
        InternalArgs.parse' noEnv [ "--internal-foo=3" ]
        |> shouldEqual
            {
                InternalFoo = 3
            }

        InternalArgsExtension.parse' noEnv [ "--internal-bar=4" ]
        |> shouldEqual
            {
                InternalBar = 4
            }

        InternalUnionArgs.parse' noEnv [ "--internal-bar=5" ]
        |> shouldEqual (
            InternalUnionArgs.Second
                {
                    InternalBar = 5
                }
        )

    [<TestCase("InternalArgsModule", false)>]
    [<TestCase("InternalArgsExtensionArgParse", false)>]
    [<TestCase("HiddenArgsModule", true)>]
    let ``A parser is as accessible as its type`` (moduleName : string, isPublic : bool) =
        let parser =
            typeof<HiddenArgs>.Assembly.GetType ("ConsumePlugin." + moduleName, throwOnError = true)

        parser.IsPublic |> shouldEqual isPublic
