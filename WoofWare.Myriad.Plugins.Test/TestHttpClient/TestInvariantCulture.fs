namespace WoofWare.Myriad.Plugins.Test

open System
open System.Globalization
open System.Net
open System.Net.Http
open NUnit.Framework
open FsUnitTyped
open PureGym

[<TestFixture>]
module TestInvariantCulture =

    /// A culture which writes everything differently, in case the machine has no data for any other.
    let private artificial () : CultureInfo =
        let culture = CultureInfo.InvariantCulture.Clone () :?> CultureInfo
        culture.NumberFormat.NegativeSign <- "~"
        culture.NumberFormat.NumberDecimalSeparator <- ","
        culture.DateTimeFormat.TimeSeparator <- "."
        culture.DateTimeFormat.DateSeparator <- "!"
        culture

    [<Test>]
    let ``Requests are the same in every culture`` () : unit =
        let proc (message : HttpRequestMessage) : HttpResponseMessage Async =
            async {
                let version = message.Headers.GetValues "X-Version" |> Seq.exactlyOne
                let limit = message.Headers.GetValues "X-Limit" |> Seq.exactlyOne
                let resp = new HttpResponseMessage (HttpStatusCode.OK)
                resp.Content <- new StringContent ($"%s{version} %s{limit} %s{message.RequestUri.AbsoluteUri}")
                return resp
            }

        use client = HttpClientMock.make (Uri "https://example.com") proc

        let api =
            ApiWithCultureSensitiveTypes.make (fun () -> -1.5) (fun () -> Some -2) client

        let time = DateTime (2024, 1, 15, 13, 4, 5)

        let request () : string =
            api
                .Get(
                    DateOnly (2024, 1, 15),
                    time,
                    -3I,
                    DateTimeOffset (time, TimeSpan.FromHours -2.5),
                    -1.5,
                    [ 2.5m ; 3m ],
                    0.5<measure>,
                    1.5< / measure>,
                    -2.5,
                    -7n
                )
                .Result

        let currentCulture = CultureInfo.CurrentCulture

        try
            Array.append [| artificial () |] (CultureInfo.GetCultures CultureTypes.AllCultures)
            |> Array.map (fun culture ->
                CultureInfo.CurrentCulture <- culture
                request ()
            )
            |> Array.distinct
            |> shouldEqual
                [|
                    "-1.5 -2 https://example.com/endpoint/2024-01-15/2024-01-15T13%3A04%3A05/-3?offset=2024-01-15T13%3A04%3A05-02%3A30&ratio=-1.5&price=2.5&price=3&mass=0.5&speed=1.5&double=-2.5&native=-7"
                |]
        finally
            CultureInfo.CurrentCulture <- currentCulture
