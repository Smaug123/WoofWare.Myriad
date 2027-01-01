namespace WoofWare.Myriad.Plugins.Test

open NUnit.Framework
open FsUnitTyped
open ConsumePlugin

/// A field whose type doesn't mention the union is passed to the cata unchanged, whatever its type is.
[<TestFixture>]
module TestOtherFields =
    let private describe : OtherFieldsCata<int, string> =
        {
            OtherFields =
                { new OtherFieldsCataCase<int, string> with
                    member _.Leaf number strings map =
                        let number = number |> Option.map string<int> |> Option.defaultValue "none"
                        let strings = String.concat "," strings

                        let map =
                            map |> Map.toSeq |> Seq.map (fun (k, v) -> $"%s{k}=%i{v}") |> String.concat ","

                        $"leaf(%s{number};%s{strings};%s{map})"

                    member _.Function f = $"function(%s{f 3})"

                    member _.Tuple pair name =
                        $"tuple(%i{fst pair};%s{snd pair};%s{name})"

                    member _.Beside c child numbers =
                        let c =
                            match c with
                            | Const.Verbatim i -> string<int> i
                            | Const.String s -> s

                        $"beside(%s{c};%s{child};%i{List.length numbers})"

                    member _.InRecord rename pair child =
                        rename $"record(%i{fst pair};%i{snd pair};%s{child})"

                    member _.Anonymous record area density keys =
                        $"anonymous(%i{record.Value};%.0f{float area};%.0f{float density};%i{keys.Count})"
                }
        }

    [<Test>]
    let ``Fields of any type are passed on`` () =
        let leaf = OtherFields.Leaf (Some 1, [| "a" ; "b" |], Map.ofList [ "x", 2 ])

        let value =
            OtherFields.Beside (
                Const.Verbatim 4,
                OtherFields.InRecord
                    {
                        Rename = fun s -> s.ToUpperInvariant ()
                        Pair = 5, 6
                        Child = leaf
                    },
                [ Some 1 ; None ]
            )

        OtherFieldsCata.runOtherFields describe value
        |> shouldEqual "beside(4;RECORD(5;6;LEAF(1;A,B;X=2));2)"

        OtherFieldsCata.runOtherFields describe (OtherFields.Function (fun i -> string<int> (i + 1)))
        |> shouldEqual "function(4)"

        OtherFieldsCata.runOtherFields describe (OtherFields.Tuple ((1, "a"), "b"))
        |> shouldEqual "tuple(1;a;b)"

        OtherFieldsCata.runOtherFields
            describe
            (OtherFields.Anonymous (
                {|
                    Value = 1
                |},
                2.0<side^2>,
                3.0< / side>,
                System.Collections.Generic.Dictionary<string, int>().Keys
            ))
        |> shouldEqual "anonymous(1;2;3;0)"
