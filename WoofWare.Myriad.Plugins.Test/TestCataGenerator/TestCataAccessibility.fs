namespace WoofWare.Myriad.Plugins.Test

open NUnit.Framework
open FsUnitTyped
open ConsumePlugin

[<TestFixture>]
module TestCataAccessibility =
    let private sumCata : InternalTreeCata<int> =
        {
            InternalTree =
                { new InternalTreeCataCase<int> with
                    member _.Leaf i = i
                    member _.Branch left right = left + right
                }
        }

    [<Test>]
    let ``A catamorphism over an internal type works`` () =
        InternalTree.Branch
            {
                Left = InternalTree.Leaf 1
                Right = InternalTree.Leaf 2
            }
        |> InternalTreeCata.runInternalTree sumCata
        |> shouldEqual 3

    [<Test>]
    let ``A catamorphism over an internal type is internal`` () =
        typeof<InternalTreeCata<int>>.IsNotPublic |> shouldEqual true
        typeof<InternalTreeCataCase<int>>.IsNotPublic |> shouldEqual true

    [<Test>]
    let ``A catamorphism over a public type with an internal representation is public`` () =
        typeof<HiddenTreeCata<int>>.IsPublic |> shouldEqual true
        typeof<HiddenTreeCataCase<int>>.IsPublic |> shouldEqual true
