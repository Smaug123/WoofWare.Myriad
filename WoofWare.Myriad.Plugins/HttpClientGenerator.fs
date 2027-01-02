namespace WoofWare.Myriad.Plugins

open System.Net.Http
open Fantomas.FCS.Syntax
open WoofWare.Whippet.Fantomas

type internal HttpClientGeneratorOutputSpec =
    {
        ExtensionMethods : bool
    }

[<RequireQualifiedAccess>]
module internal HttpClientGenerator =
    open Fantomas.FCS.Text.Range

    [<RequireQualifiedAccess>]
    type PathSpec =
        | Verbatim of string
        | MatchArgName

    type HttpAttribute =
        // TODO: Format parameter to these attrs
        | Query of string option
        | Path of PathSpec
        | Body

    type Parameter =
        {
            Attributes : HttpAttribute list
            IsOptional : bool
            Id : Ident option
            Type : SynType
        }

    [<RequireQualifiedAccess>]
    type BodyParamMethods =
        | StringContent
        | StreamContent
        | ByteArrayContent
        | HttpContent
        | Serialise of SynType

        override this.ToString () =
            match this with
            | BodyParamMethods.Serialise _ -> "ToString"
            | BodyParamMethods.ByteArrayContent -> "ByteArrayContent"
            | BodyParamMethods.StringContent -> "StringContent"
            | BodyParamMethods.StreamContent -> "StreamContent"
            | BodyParamMethods.HttpContent -> "HttpContent"

    type MemberInfo =
        {
            /// E.g. HttpMethod.Get
            HttpMethod : HttpMethod
            /// E.g. SynExpr.Const "v1/gyms/{gym_id}/attendance"
            UrlTemplate : SynExpr
            TaskReturnType : SynType
            Args : Parameter list
            Identifier : Ident
            EnsureSuccessHttpCode : bool
            BaseAddress : SynExpr option
            BasePath : SynExpr option
            Accessibility : SynAccess option
            /// Headers which apply *only* to this endpoint.
            /// For example, SynConst "Authorization" and SynConst "token BLAH".
            Headers : (SynExpr * SynExpr) list
        }

    /// Allocate an identifier based on `desired` that does not clash with any name in `taken`.
    /// Returns `desired` unchanged when it is free — so a caller that doesn't collide never
    /// perturbs the generated output — and otherwise appends the least positive integer suffix
    /// that avoids every taken name.
    let freshName (desired : string) (taken : Set<string>) : string =
        if not (taken.Contains desired) then
            desired
        else
            let mutable suffix = 0
            let mutable candidate = desired

            while taken.Contains candidate do
                suffix <- suffix + 1
                candidate <- $"%s{desired}%i{suffix}"

            candidate

    let httpMethodString (m : HttpMethod) : string =
        if m = HttpMethod.Get then "Get"
        elif m = HttpMethod.Post then "Post"
        elif m = HttpMethod.Delete then "Delete"
        elif m = HttpMethod.Patch then "Patch"
        elif m = HttpMethod.Options then "Options"
        elif m = HttpMethod.Head then "Head"
        elif m = HttpMethod.Put then "Put"
        elif m = HttpMethod.Trace then "Trace"
        else failwith $"Unrecognised method: %+A{m}"

    /// The Content-Type header value to declare on a StringContent body, whose text the
    /// generated code always UTF-8-encodes. When the declaration is a compile-time constant:
    /// if it pins no charset we append the UTF-8 we actually send, if it pins UTF-8 it passes
    /// through, and if it pins anything else we refuse to generate — relabelling UTF-8 bytes
    /// as another charset would corrupt every non-ASCII body. An unparseable constant is also
    /// refused: the emitted code would throw FormatException on every request. A computed
    /// value passes through untouched (we can't inspect it).
    let withStringContentCharset (contentType : SynExpr) : SynExpr =
        match contentType with
        | SynExpr.Const (SynConst.String (s, _, _), _) ->
            // The BCL parser is quote-aware: a ';' inside a quoted parameter value (e.g.
            // profile="a;b") must not be mistaken for a parameter separator.
            match System.Net.Http.Headers.MediaTypeHeaderValue.TryParse s with
            | false, _ -> failwith $"Could not parse Content-Type header value '%s{s}' as a media type."
            | true, parsed ->

            match parsed.CharSet with
            | null
            | "" ->
                parsed.CharSet <- "utf-8"
                SynExpr.CreateConst (parsed.ToString ())
            | declared ->
                let declared = declared.Trim '"'

                if
                    declared.Equals ("utf-8", System.StringComparison.OrdinalIgnoreCase)
                    || declared.Equals ("utf8", System.StringComparison.OrdinalIgnoreCase)
                then
                    contentType
                else
                    failwith
                        $"Content-Type '%s{s}' declares charset '%s{declared}', but generated string bodies are always UTF-8-encoded; refusing to mislabel them. Declare charset=utf-8 or drop the parameter."
        | _ -> contentType

    /// E.g. converts `[<Get "blah">]` to (HttpMethod.Get, SynExpr.Const "blah")
    let extractHttpInformation (attrs : SynAttribute list) : HttpMethod * SynExpr =
        let matchingAttrs =
            attrs
            |> List.choose (fun attr ->
                match SynLongIdent.toString attr.TypeName with
                | "Get"
                | "GetAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Get"
                | "WoofWare.Myriad.Plugins.RestEase.GetAttribute"
                | "RestEase.Get"
                | "RestEase.GetAttribute" -> Some (HttpMethod.Get, attr.ArgExpr)
                | "Post"
                | "PostAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Post"
                | "WoofWare.Myriad.Plugins.RestEase.PostAttribute"
                | "RestEase.Post"
                | "RestEase.PostAttribute" -> Some (HttpMethod.Post, attr.ArgExpr)
                | "Put"
                | "PutAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Put"
                | "WoofWare.Myriad.Plugins.RestEase.PutAttribute"
                | "RestEase.Put"
                | "RestEase.PutAttribute" -> Some (HttpMethod.Put, attr.ArgExpr)
                | "Delete"
                | "DeleteAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Delete"
                | "WoofWare.Myriad.Plugins.RestEase.DeleteAttribute"
                | "RestEase.Delete"
                | "RestEase.DeleteAttribute" -> Some (HttpMethod.Delete, attr.ArgExpr)
                | "Head"
                | "HeadAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Head"
                | "WoofWare.Myriad.Plugins.RestEase.HeadAttribute"
                | "RestEase.Head"
                | "RestEase.HeadAttribute" -> Some (HttpMethod.Head, attr.ArgExpr)
                | "Options"
                | "OptionsAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Options"
                | "WoofWare.Myriad.Plugins.RestEase.OptionsAttribute"
                | "RestEase.Options"
                | "RestEase.OptionsAttribute" -> Some (HttpMethod.Options, attr.ArgExpr)
                | "Patch"
                | "PatchAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Patch"
                | "WoofWare.Myriad.Plugins.RestEase.PatchAttribute"
                | "RestEase.Patch"
                | "RestEase.PatchAttribute" -> Some (HttpMethod.Patch, attr.ArgExpr)
                | "Trace"
                | "TraceAttribute"
                | "WoofWare.Myriad.Plugins.RestEase.Trace"
                | "WoofWare.Myriad.Plugins.RestEase.TraceAttribute"
                | "RestEase.Trace"
                | "RestEase.TraceAttribute" -> Some (HttpMethod.Trace, attr.ArgExpr)
                | _ -> None
            )

        match matchingAttrs with
        | [ (meth, arg) ] -> meth, arg
        | [] -> failwith "Required exactly one recognised RestEase attribute on member, but got none"
        | matchingAttrs ->
            failwith $"Required exactly one recognised RestEase attribute on member, but got %i{matchingAttrs.Length}"

    /// Get the args associated with the Header attributes within the list.
    let extractHeaderInformation (attrs : SynAttribute list) : SynExpr list list =
        attrs
        |> List.choose (fun attr ->
            match SynLongIdent.toString attr.TypeName with
            | "Header"
            | "HeaderAttribute"
            | "RestEase.Header"
            | "RestEase.HeaderAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.Header"
            | "WoofWare.Myriad.Plugins.RestEase.HeaderAttribute" ->
                match attr.ArgExpr with
                | SynExpr.Paren (SynExpr.Tuple (_, [ v1 ; v2 ], _, _), _, _, _) ->
                    Some [ SynExpr.stripOptionalParen v1 ; SynExpr.stripOptionalParen v2 ]
                | e -> Some [ SynExpr.stripOptionalParen e ]
            | _ -> None
        )

    let private (|ParenthesisedBool|_|) (expr : SynExpr) : bool option =
        match SynExpr.stripOptionalParen expr with
        | SynExpr.Const (SynConst.Bool value, _) -> Some value
        | _ -> None

    /// What the AllowAnyStatusCode attribute says, if it's in the list.
    let allowsAnyStatusCode (attrs : SynAttribute list) : bool option =
        attrs
        |> List.tryPick (fun attr ->
            match SynLongIdent.toString attr.TypeName with
            | "AllowAnyStatusCode"
            | "AllowAnyStatusCodeAttribute"
            | "RestEase.AllowAnyStatusCode"
            | "RestEase.AllowAnyStatusCodeAttribute" ->
                match SynExpr.stripOptionalParen attr.ArgExpr with
                | SynExpr.Const (SynConst.Unit, _) -> Some true
                | ParenthesisedBool value -> Some value
                // `AllowAnyStatusCode = value` sets the attribute's property, and `allowAnyStatusCode = value` names
                // the argument of its constructor.
                | SynExpr.App (_, _, SynExpr.App (_, true, _, SynExpr.Ident property, _), ParenthesisedBool value, _) when
                    property.idText = "AllowAnyStatusCode" || property.idText = "allowAnyStatusCode"
                    ->
                    Some value
                | arg -> failwith $"unrecognised arg to the AllowAnyStatusCode attribute: %+A{arg}"
            | _ -> None
        )

    /// The type is a number with a unit of measure, or is one of these types.
    let rec private (|CultureSensitive|_|) (ty : SynType) : unit option =
        match ty with
        | SynType.App (NumberType _, _, [ _ ], _, _, _, _) -> Some ()
        | SynType.App (CultureSensitive, _, [ _ ], _, _, _, _) -> Some ()
        | SynType.LongIdent name ->
            match List.last(name.LongIdent).idText with
            | "SByte"
            | "Byte"
            | "Int16"
            | "UInt16"
            | "Int32"
            | "UInt32"
            | "Int64"
            | "UInt64"
            | "Int128"
            | "UInt128"
            | "nativeint"
            | "unativeint"
            | "IntPtr"
            | "UIntPtr"
            | "Half"
            | "Single"
            | "Double"
            | "Decimal"
            | "BigInteger"
            | "TimeOnly" -> Some ()
            | _ -> None
        | _ -> None

    /// Convert this value, which has type `ty`, to the string which we put in the URL or in a header.
    /// It's the same in every culture.
    let toInvariantString (ty : SynType) (value : SynExpr) : SynExpr =
        // {value}.ToString ({format}, {culture}) would be shorter, but Fantomas sometimes breaks that before the dot,
        // where F# can't parse it.
        let format (format : string) : SynExpr =
            [
                SynExpr.createLongIdent [ "System" ; "Globalization" ; "CultureInfo" ; "InvariantCulture" ]
                SynExpr.CreateConst format
                value
            ]
            |> SynExpr.tuple
            |> SynExpr.applyFunction (SynExpr.createLongIdent [ "System" ; "String" ; "Format" ])

        match SynType.stripOptionalParen ty with
        | DateOnly -> format "{0:yyyy-MM-dd}"
        | DateTime -> format "{0:yyyy-MM-ddTHH:mm:ss}"
        | DateTimeOffset -> format "{0:yyyy-MM-ddTHH:mm:sszzz}"
        | NumberType _
        | BigInt
        | CultureSensitive -> format "{0}"
        // Not `format`, which would send an empty string for a null.
        | _ -> value |> SynExpr.callMethod "ToString"

    /// constantHeaders are a list of (headerName, headerValue)
    /// variableHeaders are a list of (headerName, selfPropertyToGetValueOf, typeOfThatProperty)
    let constructMember
        (constantHeaders : (SynExpr * SynExpr) list)
        (variableHeaders : (SynExpr * Ident * SynType) list)
        (info : MemberInfo)
        : SynMemberDefn
        =
        let args =
            info.Args
            |> List.map (fun arg ->
                let argName =
                    match arg.Id with
                    | None -> failwith "TODO: create an arg name"
                    | Some id -> id

                let argType =
                    if arg.IsOptional then
                        SynType.appPostfix "option" arg.Type
                    else
                        arg.Type

                // We'll be tupling these up anyway, so don't need the parens
                // around the type annotations.
                argName, SynPat.annotateTypeNoParen argType (SynPat.namedI argName)
            )

        let cancellationTokenArg =
            match List.tryLast args with
            | None -> failwith $"expected an optional cancellation token as final arg in %s{info.Identifier.idText}"
            | Some (arg, _) -> arg

        let requestUriTrailer =
            (info.UrlTemplate, info.Args)
            ||> List.fold (fun template arg ->
                (template, arg.Attributes)
                ||> List.fold (fun template attr ->
                    match attr with
                    | HttpAttribute.Path spec ->
                        let varName =
                            match arg.Id with
                            | None -> failwith "TODO: anonymous args"
                            | Some id -> id

                        let substituteId =
                            match spec with
                            | PathSpec.Verbatim s -> s
                            | PathSpec.MatchArgName -> varName.idText

                        match arg.Type with
                        | _ when arg.IsOptional ->
                            failwith $"A [<Path>] parameter can't be optional: %s{varName.idText}"
                        | OptionType _ -> failwith $"A [<Path>] parameter can't be an option: %s{varName.idText}"
                        | _ -> ()

                        template
                        |> SynExpr.callMethodArg
                            "Replace"
                            (SynExpr.tuple
                                [
                                    SynExpr.CreateConst ("{" + substituteId + "}")
                                    toInvariantString arg.Type (SynExpr.createIdent' varName)
                                    |> SynExpr.pipeThroughFunction (
                                        SynExpr.createLongIdent [ "System" ; "Uri" ; "EscapeDataString" ]
                                    )
                                ])
                    | _ -> template
                )
            )

        /// List of (query-param-key, parameter-which-provides-value)
        let queryParams =
            info.Args
            |> List.collect (fun arg ->
                arg.Attributes
                |> List.choose (fun attr ->
                    match attr with
                    | Query None ->
                        let name =
                            match arg.Id with
                            | None ->
                                failwith
                                    "Expected a name for the argument we're trying to use as an anonymous query parameter"
                            | Some name -> name.idText

                        Some (name, arg)
                    | Query (Some name) -> Some (name, arg)
                    | _ -> None
                )
            )

        // The binding we emit below is in scope for the URI, body and header expressions, all of
        // which may refer to the method's own parameters; so it must not capture any of them.
        let queryStringName =
            info.Args
            |> List.choose (fun arg -> arg.Id |> Option.map (fun id -> id.idText))
            |> Set.ofList
            |> freshName "queryString"

        // A list- or array-typed query parameter contributes one key=value pair per
        // element ("multi" collection format, RestEase's convention), and an option-typed
        // one contributes zero or one pair (omitted entirely when None), so the query
        // string is a runtime computation: we emit a `queryString` binding and then
        // splice it (with a separator, if it's nonempty) onto the URL.
        let requestUriTrailer, queryStringBindings =
            match queryParams with
            | [] -> requestUriTrailer, []
            | queryParams ->
                let urlSeparator =
                    let questionMark = SynExpr.CreateConst '?'

                    let containsQuestion =
                        info.UrlTemplate
                        |> SynExpr.callMethodArg "IndexOf" questionMark
                        |> SynExpr.greaterThanOrEqual (SynExpr.CreateConst 0)

                    SynExpr.ifThenElse containsQuestion (SynExpr.CreateConst "?") (SynExpr.CreateConst "&")
                    |> SynExpr.paren

                // Each component evaluates to a `string list` of key=value pairs.
                let components =
                    queryParams
                    |> List.map (fun (paramKey, paramValue) ->
                        let paramValueId =
                            match paramValue.Id with
                            | None -> failwith "Unable to get parameter variable name from anonymous parameter"
                            | Some id -> id

                        // "{paramKey}=" + (({value converted to string}) |> System.Uri.EscapeDataString)
                        let keyEqualsValue (ty : SynType) (value : SynExpr) =
                            toInvariantString ty value
                            |> SynExpr.paren
                            |> SynExpr.pipeThroughFunction (
                                SynExpr.createLongIdent [ "System" ; "Uri" ; "EscapeDataString" ]
                            )
                            |> SynExpr.paren
                            |> SynExpr.plus (SynExpr.CreateConst (paramKey + "="))

                        // A type is "many-valued" if it contributes a variable number of key=value
                        // pairs, so that mapping over it yields a `string list list` we must flatten.
                        let isManyValued (ty : SynType) =
                            match ty with
                            | ListType _
                            | ArrayType _
                            | OptionType _ -> true
                            | _ -> false

                        // The `string list` of key=value pairs contributed by a value of type `ty`.
                        // A collection contributes one pair per element and an option contributes the
                        // pairs of its contents (none at all when None); these compose, so e.g.
                        // `string list option` sends `Some [ "a" ; "b" ]` to [ "tag=a" ; "tag=b" ].
                        let rec expand (ty : SynType) (value : SynExpr) : SynExpr =
                            match ty with
                            | ListType eltType ->
                                value
                                |> SynExpr.pipeThroughFunction (
                                    mapElements [ "List" ; "map" ] [ "List" ; "collect" ] eltType
                                )
                            | ArrayType eltType ->
                                value
                                |> SynExpr.pipeThroughFunction (
                                    mapElements [ "Seq" ; "map" ] [ "Seq" ; "collect" ] eltType
                                )
                                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "List" ; "ofSeq" ])
                            | OptionType innerType ->
                                let mapped =
                                    value
                                    |> SynExpr.pipeThroughFunction (
                                        mapElements [ "Option" ; "map" ] [ "Option" ; "map" ] innerType
                                    )
                                    |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "toList" ])

                                if isManyValued innerType then
                                    // `Option.map` over a many-valued inner type gives a `string list option`.
                                    mapped
                                    |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "List" ; "concat" ])
                                else
                                    mapped
                            | ty -> keyEqualsValue ty value |> List.singleton |> SynExpr.listLiteral

                        /// Map `mapFn`/`collectFn` (as appropriate for whether the element type is
                        /// itself many-valued) over the elements of a collection.
                        and mapElements (mapFn : string list) (collectFn : string list) (eltType : SynType) : SynExpr =
                            let elt = SynExpr.createIdent "queryParam"

                            let fn, body =
                                if isManyValued eltType then
                                    collectFn, expand eltType elt
                                else
                                    mapFn, keyEqualsValue eltType elt

                            SynExpr.applyFunction (SynExpr.createLongIdent fn) (SynExpr.createLambda "queryParam" body)

                        // `?x : int` is an `int option` in here.
                        let paramType =
                            if paramValue.IsOptional then
                                SynType.appPostfix "option" paramValue.Type
                            else
                                paramValue.Type

                        expand paramType (SynExpr.createIdent' paramValueId)
                    )

                let queryString =
                    components
                    |> SynExpr.listLiteral
                    |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "List" ; "concat" ])
                    |> SynExpr.pipeThroughFunction (
                        SynExpr.applyFunction
                            (SynExpr.createLongIdent [ "String" ; "concat" ])
                            (SynExpr.CreateConst "&")
                    )

                let trailer =
                    SynExpr.ifThenElse
                        (SynExpr.equals (SynExpr.createIdent queryStringName) (SynExpr.CreateConst ""))
                        (SynExpr.plus urlSeparator (SynExpr.createIdent queryStringName) |> SynExpr.paren)
                        (SynExpr.CreateConst "")
                    |> SynExpr.paren
                    |> SynExpr.plus requestUriTrailer
                    |> SynExpr.paren

                trailer, [ CompExprBinding.Let (queryStringName, queryString) ]

        let requestUri =
            let uriIdent = SynExpr.createLongIdent [ "System" ; "Uri" ]

            let baseAddress = SynExpr.createLongIdent [ "client" ; "BaseAddress" ]

            let baseAddress =
                [
                    SynMatchClause.create
                        SynPat.createNull
                        (match info.BaseAddress with
                         | None ->
                             [
                                 SynExpr.applyFunction (SynExpr.createIdent "nameof") (SynExpr.paren baseAddress)
                                 SynExpr.CreateConst
                                     "No base address was supplied on the type, and no BaseAddress was on the HttpClient."
                             ]
                             |> SynExpr.tuple
                             |> SynExpr.applyFunction (SynExpr.createLongIdent [ "System" ; "ArgumentNullException" ])
                             |> SynExpr.paren
                             |> SynExpr.applyFunction (SynExpr.createIdent "raise")
                         | Some expr -> SynExpr.applyFunction uriIdent expr)
                    SynMatchClause.create (SynPat.named "v") (SynExpr.createIdent "v")
                ]
                |> SynExpr.createMatch baseAddress
                |> SynExpr.paren

            let baseAddress =
                match info.BasePath with
                | None -> baseAddress
                | Some basePath ->
                    [
                        yield baseAddress

                        yield
                            SynExpr.applyFunction
                                uriIdent
                                (SynExpr.tuple
                                    [ basePath ; SynExpr.createLongIdent [ "System" ; "UriKind" ; "Relative" ] ])
                    ]
                    |> SynExpr.tuple
                    |> SynExpr.applyFunction uriIdent

            [
                yield baseAddress

                yield
                    SynExpr.applyFunction
                        uriIdent
                        (SynExpr.tuple
                            [
                                requestUriTrailer
                                SynExpr.createLongIdent [ "System" ; "UriKind" ; "Relative" ]
                            ])
            ]
            |> SynExpr.tuple
            |> SynExpr.applyFunction uriIdent

        let bodyParams =
            info.Args
            |> List.collect (fun arg ->
                arg.Attributes
                |> List.choose (fun attr ->
                    match attr with
                    | HttpAttribute.Body -> Some arg
                    | _ -> None
                )
            )

        let bodyParam =
            match bodyParams with
            | [] -> None
            | [ x ] ->
                // TODO: body serialisation method
                let paramName =
                    match x.Id with
                    | None -> failwith "Anonymous [<Body>] parameter is unsupported"
                    | Some id -> id

                match x.Type with
                | Stream -> Some (BodyParamMethods.StreamContent, paramName)
                | String -> Some (BodyParamMethods.StringContent, paramName)
                | ArrayType Byte -> Some (BodyParamMethods.ByteArrayContent, paramName)
                | HttpContent -> Some (BodyParamMethods.HttpContent, paramName)
                | ty -> Some (BodyParamMethods.Serialise ty, paramName)
            | _ -> failwith "You can only have at most one [<Body>] parameter on a method."

        let httpReqMessageConstructor =
            [
                SynExpr.equals
                    (SynExpr.createIdent "Method")
                    (SynExpr.createLongIdent
                        [ "System" ; "Net" ; "Http" ; "HttpMethod" ; httpMethodString info.HttpMethod ])
                SynExpr.equals (SynExpr.createIdent "RequestUri") (SynExpr.createIdent "uri")
            ]
            |> SynExpr.tupleNoParen

        let returnExpr =
            match info.TaskReturnType with
            | HttpResponseMessage -> SynExpr.createIdent "response"
            | String -> SynExpr.createIdent "responseString"
            | Stream -> SynExpr.createIdent "responseStream"
            | RestEaseResponseType contents ->
                match JsonNodeWithNullability.Identify contents with
                | CannotBeNull ->
                    let deserialiser =
                        JsonParseGenerator.parseNonNullableNode
                            None
                            JsonParseGenerator.JsonParseOption.None
                            contents
                            (SynExpr.createIdent "jsonNode")
                        |> SynExpr.paren
                        |> SynExpr.createThunk

                    // new RestEase.Response (content : string, response : HttpResponseMessage, deserialiser : unit -> 'T)
                    SynExpr.createNew
                        (SynType.app' (SynType.createLongIdent' [ "RestEase" ; "Response" ]) [ SynType.Anon range0 ])
                        (SynExpr.tupleNoParen
                            [
                                SynExpr.createIdent "responseString"
                                SynExpr.createIdent "response"
                                deserialiser
                            ])
                | Nullable ->
                    let deserialiser =
                        JsonParseGenerator.parseNullableNode
                            None
                            JsonParseGenerator.JsonParseOption.None
                            contents
                            (SynExpr.createIdent "jsonNode")
                        |> SynExpr.paren
                        |> SynExpr.createThunk

                    // new RestEase.Response (content : string, response : HttpResponseMessage, deserialiser : unit -> 'T)
                    SynExpr.createNew
                        (SynType.app' (SynType.createLongIdent' [ "RestEase" ; "Response" ]) [ SynType.Anon range0 ])
                        (SynExpr.tupleNoParen
                            [
                                SynExpr.createIdent "responseString"
                                SynExpr.createIdent "response"
                                deserialiser
                            ])
            | retType ->
                match JsonNodeWithNullability.Identify retType with
                | Nullable ->
                    JsonParseGenerator.parseNullableNode
                        None
                        JsonParseGenerator.JsonParseOption.None
                        retType
                        (SynExpr.createIdent "jsonNode")
                | CannotBeNull ->
                    JsonParseGenerator.parseNonNullableNode
                        None
                        JsonParseGenerator.JsonParseOption.None
                        retType
                        (SynExpr.createIdent "jsonNode")

        let contentTypeHeader, memberHeaders =
            info.Headers
            |> List.partition (fun (headerName, _headerValue) ->
                match headerName |> SynExpr.stripOptionalParen with
                | SynExpr.Const (SynConst.String (s, _, _), _) ->
                    System.String.Equals (s, "Content-Type", System.StringComparison.OrdinalIgnoreCase)
                | _ -> false
            )

        let contentTypeHeader =
            match contentTypeHeader with
            | [] ->
                // Set application/json if we *know* we're sending JSON
                match bodyParam with
                | Some (BodyParamMethods.Serialise _, _) -> Some (SynExpr.CreateConst "application/json")
                | _ -> None
            | [ _, ct ] ->
                // Sigh, Gitea in particular passes "json" here
                match SynExpr.stripOptionalParen ct with
                | SynExpr.Const (SynConst.String ("json", _, _), _) -> Some (SynExpr.CreateConst "application/json")
                | SynExpr.Const (SynConst.String ("html", _, _), _) -> Some (SynExpr.CreateConst "text/html")
                | ct -> Some ct
            | _ -> failwith "Unexpectedly got multiple Content-Type headers"

        // Assign the declared Content-Type to content the generated code has just constructed.
        // StringContent's `mediaType` constructor argument throws FormatException on
        // parameterised values like "application/json; charset=utf-8", so we parse the full
        // header value instead.
        let setContentType (contentType : SynExpr) : CompExprBinding =
            SynExpr.assign
                (SynLongIdent.createS' [ "queryParams" ; "Headers" ; "ContentType" ])
                (SynExpr.applyFunction
                    (SynExpr.createLongIdent
                        [ "System" ; "Net" ; "Http" ; "Headers" ; "MediaTypeHeaderValue" ; "Parse" ])
                    (SynExpr.paren contentType))
            |> Do

        let createStringContent (contents : SynExpr) =
            SynExpr.createNew (SynType.createLongIdent' [ "System" ; "Net" ; "Http" ; "StringContent" ]) contents

        let handleBodyParams =
            match bodyParam with
            | None -> []
            | Some (bodyParamType, bodyParamName) ->
                match bodyParamType with
                | BodyParamMethods.StringContent ->
                    [
                        Let ("queryParams", createStringContent (SynExpr.createIdent' bodyParamName))
                        match contentTypeHeader with
                        | None -> ()
                        | Some ct -> setContentType (withStringContentCharset ct)
                        Do (
                            SynExpr.assign
                                (SynLongIdent.createS' [ "httpMessage" ; "Content" ])
                                (SynExpr.createIdent "queryParams")
                        )
                    ]
                | BodyParamMethods.StreamContent
                | BodyParamMethods.ByteArrayContent ->
                    [
                        Let (
                            "queryParams",
                            SynExpr.createNew
                                (SynType.createLongIdent'
                                    [ "System" ; "Net" ; "Http" ; (bodyParamType : BodyParamMethods).ToString () ])
                                (SynExpr.createIdent' bodyParamName)
                        )
                        // No charset defaulting here: these bodies are raw bytes, not text we encoded.
                        match contentTypeHeader with
                        | None -> ()
                        | Some ct -> setContentType ct
                        Do (
                            SynExpr.assign
                                (SynLongIdent.createS' [ "httpMessage" ; "Content" ])
                                (SynExpr.createIdent "queryParams")
                        )
                    ]
                | BodyParamMethods.HttpContent ->
                    // Caller-owned content: the caller controls its headers, so we don't stamp
                    // any declared Content-Type over theirs.
                    [
                        Do (
                            SynExpr.assign
                                (SynLongIdent.createS' [ "httpMessage" ; "Content" ])
                                (SynExpr.createIdent' bodyParamName)
                        )
                    ]
                | BodyParamMethods.Serialise ty ->
                    let isNullable =
                        match JsonNodeWithNullability.Identify ty with
                        | CannotBeNull -> false
                        | Nullable -> true

                    let serialiseToString (body : SynExpr) =
                        match JsonSerializeGenerator.trySerializeNodeToJsonString ty with
                        | Some serialise -> body |> SynExpr.pipeThroughFunction serialise
                        | None ->
                            body
                            |> SynExpr.pipeThroughFunction (
                                fst (
                                    (if isNullable then
                                         JsonSerializeGenerator.serializeNodeNullable
                                     else
                                         JsonSerializeGenerator.serializeNodeNonNullable)
                                        WriteNumbers.AsNumbers
                                        ty
                                )
                            )
                            |> SynExpr.pipeThroughFunction (
                                SynExpr.createLambda
                                    "node"
                                    (if isNullable then
                                         SynExpr.createMatch
                                             (SynExpr.createIdent "node")
                                             [
                                                 SynMatchClause.create
                                                     (SynPat.named "None")
                                                     (SynExpr.CreateConst "null")
                                                 SynMatchClause.create
                                                     (SynPat.nameWithArgs "Some" [ SynPat.named "node" ])
                                                     (SynExpr.applyFunction
                                                         (SynExpr.createLongIdent [ "node" ; "ToJsonString" ])
                                                         (SynExpr.CreateConst ()))
                                             ]
                                     else
                                         (SynExpr.applyFunction
                                             (SynExpr.createLongIdent [ "node" ; "ToJsonString" ])
                                             (SynExpr.CreateConst ())))
                            )

                    [
                        Let (
                            "queryParams",
                            createStringContent (SynExpr.createIdent' bodyParamName |> serialiseToString)
                        )
                        // `contentTypeHeader` is always Some here: it defaults to
                        // application/json for a serialised body.
                        match contentTypeHeader with
                        | None -> ()
                        | Some ct -> setContentType (withStringContentCharset ct)
                        Do (
                            SynExpr.assign
                                (SynLongIdent.createS' [ "httpMessage" ; "Content" ])
                                (SynExpr.createIdent "queryParams")
                        )
                    ]

        let implementation =
            let responseString =
                LetBang (
                    "responseString",
                    SynExpr.awaitTask (
                        SynExpr.applyFunction
                            (SynExpr.createLongIdent [ "response" ; "Content" ; "ReadAsStringAsync" ])
                            (SynExpr.createIdent "ct")
                    )
                )

            let responseStream =
                LetBang (
                    "responseStream",
                    SynExpr.awaitTask (
                        SynExpr.applyFunction
                            (SynExpr.createLongIdent [ "response" ; "Content" ; "ReadAsStreamAsync" ])
                            (SynExpr.createIdent "ct")
                    )
                )

            let jsonNode =
                LetBang (
                    "jsonNode",
                    SynExpr.awaitTask (
                        SynExpr.applyFunction
                            (SynExpr.createLongIdent
                                [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ; "ParseAsync" ])
                            (SynExpr.tuple
                                [
                                    SynExpr.createIdent "responseStream"
                                    SynExpr.equals (SynExpr.createIdent "cancellationToken") (SynExpr.createIdent "ct")
                                ])
                    )
                )

            let jsonNodeWithoutNull =
                match JsonNodeWithNullability.Identify info.TaskReturnType with
                | Nullable ->
                    Let (
                        "jsonNode",
                        SynExpr.createIdent "jsonNode"
                        |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
                    )
                | CannotBeNull ->
                    Let (
                        "jsonNode",
                        JsonSerializeGenerator.assertNotNull
                            (Ident.create "jsonNode")
                            (SynExpr.CreateConst
                                $"Response from server was the JSON null object; expected a non-nullable type %s{SynType.toHumanReadableString info.TaskReturnType}")
                            (SynExpr.createIdent "jsonNode")
                    )

            let setVariableHeaders =
                variableHeaders
                |> List.map (fun (headerName, callToGetValue, ty) ->
                    let addHeader (ty : SynType) (value : SynExpr) : SynExpr =
                        [ headerName ; toInvariantString ty value ]
                        |> SynExpr.tuple
                        |> SynExpr.applyFunction (SynExpr.createLongIdent [ "httpMessage" ; "Headers" ; "Add" ])

                    let property = SynExpr.createLongIdent' [ Ident.create "this" ; callToGetValue ]

                    match ty with
                    | OptionType ty ->
                        // Leave the header out if it has no value.
                        property
                        |> SynExpr.pipeThroughFunction (
                            SynExpr.applyFunction
                                (SynExpr.createLongIdent [ "Option" ; "iter" ])
                                (SynExpr.createLambda "headerValue" (addHeader ty (SynExpr.createIdent "headerValue")))
                        )
                    | ty -> addHeader ty property
                    |> Do
                )

            let setConstantHeaders =
                constantHeaders
                |> List.map (fun (headerName, headerValue) ->
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "httpMessage" ; "Headers" ; "Add" ])
                        (SynExpr.tuple [ headerName ; headerValue ])
                    |> Do
                )

            let setMemberHeaders =
                memberHeaders
                |> List.map (fun (headerName, headerValue) ->
                    // Best-effort: assume this is a message header.
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "httpMessage" ; "Headers" ; "Add" ])
                        (SynExpr.tuple [ headerName ; headerValue ])
                    |> Do
                )

            [
                yield LetBang ("ct", SynExpr.createLongIdent [ "Async" ; "CancellationToken" ])
                yield! queryStringBindings
                yield Let ("uri", requestUri)
                // Disposing an HttpRequestMessage disposes its Content. When the body wraps a caller-owned resource
                // (a Stream the caller supplied, or an HttpContent the caller constructed), disposing it would tear
                // down a resource whose lifetime is the caller's responsibility, so in those cases we don't dispose
                // the request message.
                let bodyOwnedByCaller =
                    match bodyParam with
                    | Some (BodyParamMethods.StreamContent, _)
                    | Some (BodyParamMethods.HttpContent, _) -> true
                    | _ -> false

                yield
                    (if bodyOwnedByCaller then Let else Use) (
                        "httpMessage",
                        SynExpr.createNew
                            (SynType.createLongIdent' [ "System" ; "Net" ; "Http" ; "HttpRequestMessage" ])
                            httpReqMessageConstructor
                    )

                yield! handleBodyParams

                yield! setVariableHeaders
                yield! setConstantHeaders
                yield! setMemberHeaders

                yield
                    LetBang (
                        "response",
                        SynExpr.awaitTask (
                            SynExpr.applyFunction
                                (SynExpr.createLongIdent [ "client" ; "SendAsync" ])
                                (SynExpr.tuple [ SynExpr.createIdent "httpMessage" ; SynExpr.createIdent "ct" ])
                        )
                    )

                if info.EnsureSuccessHttpCode then
                    yield
                        Let (
                            "response",
                            SynExpr.applyFunction
                                (SynExpr.createLongIdent [ "response" ; "EnsureSuccessStatusCode" ])
                                (SynExpr.CreateConst ())
                        )
                // `use response = response`, to dispose the HttpResponseMessage once we've extracted what we need
                // from it. We only do this when ownership of the response (or a resource whose lifetime is tied to
                // it, like its content stream) is *not* passed back to the caller.
                let disposeResponse = Use ("response", SynExpr.createIdent "response")

                match info.TaskReturnType with
                | HttpResponseMessage ->
                    // We hand the response back to the caller, so they're responsible for disposing it.
                    ()
                | RestEaseResponseType _ ->
                    // The RestEase.Response we construct wraps (and takes ownership of) the response.
                    yield responseString
                    yield responseStream
                    yield jsonNode
                    yield jsonNodeWithoutNull
                | String ->
                    yield disposeResponse
                    yield responseString
                | Stream ->
                    // The stream we hand back is backed by the response's content, whose lifetime is therefore the
                    // caller's responsibility; disposing the response here would dispose the stream out from under them.
                    yield responseStream
                | UnitType ->
                    // What we're returning doesn't depend on the content, so don't bother reading it!
                    yield disposeResponse
                | _ ->
                    yield disposeResponse
                    yield responseStream
                    yield jsonNode
                    yield jsonNodeWithoutNull
            ]
            |> SynExpr.createCompExpr "async" returnExpr
            |> SynExpr.startAsTask cancellationTokenArg

        let thisIdent =
            if variableHeaders.IsEmpty then "_" else "this"
            |> Ident.create

        let args = args |> List.map snd |> SynPat.tuple |> List.singleton

        SynBinding.basic [ thisIdent ; info.Identifier ] args implementation
        |> SynBinding.withAccessibility info.Accessibility
        |> SynMemberDefn.memberImplementation

    let getHttpAttributes (attrs : SynAttribute list) : HttpAttribute list =
        attrs
        |> List.choose (fun attr ->
            match SynLongIdent.toString attr.TypeName with
            | "RestEase.Query"
            | "RestEase.QueryAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.Query"
            | "WoofWare.Myriad.Plugins.RestEase.QueryAttribute"
            | "Query"
            | "QueryAttribute" ->
                match attr.ArgExpr |> SynExpr.stripOptionalParen with
                | SynExpr.Const (SynConst.Unit, _) -> Some (HttpAttribute.Query None)
                | SynExpr.Const (SynConst.String (s, SynStringKind.Regular, _), _) ->
                    Some (HttpAttribute.Query (Some s))
                | SynExpr.Const (a, _) -> failwith $"unrecognised constant arg to the Query attribute: %+A{a}"
                | arg -> failwith $"unrecognised arg to the Query attribute: %+A{arg}"
            | "RestEase.Path"
            | "RestEase.PathAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.Path"
            | "WoofWare.Myriad.Plugins.RestEase.PathAttribute"
            | "Path"
            | "PathAttribute" ->
                match attr.ArgExpr |> SynExpr.stripOptionalParen with
                | SynExpr.Const (SynConst.String (s, SynStringKind.Regular, _), _) ->
                    Some (HttpAttribute.Path (PathSpec.Verbatim s))
                | SynExpr.Const (SynConst.Unit, _) -> Some (HttpAttribute.Path PathSpec.MatchArgName)
                | SynExpr.Const (a, _) -> failwith $"unrecognised constant arg to the Path attribute: %+A{a}"
                | arg -> failwith $"unrecognised arg to the Path attribute: %+A{arg}"
            | "RestEase.Body"
            | "RestEase.BodyAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.Body"
            | "WoofWare.Myriad.Plugins.RestEase.BodyAttribute"
            | "Body"
            | "BodyAttribute" ->
                match attr.ArgExpr with
                | SynExpr.Const (SynConst.Unit, _) -> Some HttpAttribute.Body
                | SynExpr.Const (a, _) -> failwith $"unrecognised constant arg to the Body attribute: %+A{a}"
                | arg -> failwith $"unrecognised arg to the Body attribute: %+A{arg}"
            // RestEase has these too. Without this, we would leave the argument out of the request.
            | "RestEase.Header"
            | "RestEase.HeaderAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.Header"
            | "WoofWare.Myriad.Plugins.RestEase.HeaderAttribute"
            | "Header"
            | "HeaderAttribute"
            | "RestEase.QueryMap"
            | "RestEase.QueryMapAttribute"
            | "QueryMap"
            | "QueryMapAttribute"
            | "RestEase.RawQueryString"
            | "RestEase.RawQueryStringAttribute"
            | "RawQueryString"
            | "RawQueryStringAttribute" as attr ->
                failwith $"The attribute [<%s{attr}>] is not supported on a parameter of a method."
            | _ -> None
        )

    let extractBasePath (attrs : SynAttribute list) : SynExpr option =
        attrs
        |> List.tryPick (fun attr ->
            match SynLongIdent.toString attr.TypeName with
            | "BasePath"
            | "RestEase.BasePath"
            | "WoofWare.Myriad.Plugins.RestEase.BasePath"
            | "BasePathAttribute"
            | "RestEase.BasePathAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.BasePathAttribute" -> Some attr.ArgExpr
            | _ -> None
        )

    let extractBaseAddress (attrs : SynAttribute list) : SynExpr option =
        attrs
        |> List.tryPick (fun attr ->
            match SynLongIdent.toString attr.TypeName with
            | "BaseAddress"
            | "RestEase.BaseAddress"
            | "WoofWare.Myriad.Plugins.RestEase.BaseAddress"
            | "BaseAddressAttribute"
            | "RestEase.BaseAddressAttribute"
            | "WoofWare.Myriad.Plugins.RestEase.BaseAddressAttribute" -> Some attr.ArgExpr
            | _ -> None
        )

    let insertTrailingSlash (path : SynExpr) : SynExpr =
        match path |> SynExpr.stripOptionalParen with
        | SynExpr.Const (SynConst.String (s, _, _), _) ->
            if s.EndsWith '/' then
                path
            else
                SynExpr.CreateConst (s + "/")
        | _ -> SynExpr.plus (SynExpr.paren path) (SynExpr.CreateConst "/")

    let createModule
        (opens : SynOpenDeclTarget list)
        (ns : LongIdent)
        (interfaceType : SynTypeDefn, spec : HttpClientGeneratorOutputSpec)
        : SynModuleOrNamespace
        =
        let interfaceType = AstHelper.parseInterface interfaceType

        if not (List.isEmpty interfaceType.Inherits) then
            failwith
                "HttpClientGenerator does not support inheritance. Remove the `inherit` keyword if you want to use this generator."

        let constantHeaders =
            interfaceType.Attributes
            |> extractHeaderInformation
            |> List.map (fun exprs ->
                match exprs with
                | [ key ; value ] -> key, value
                | [] ->
                    failwith
                        "Expected constant header parameters to be of the form [<Header (key, value)>], but got no args"
                | [ _ ] ->
                    failwith
                        "Expected constant header parameters to be of the form [<Header (key, value)>], but got only one arg"
                | _ ->
                    failwith
                        "Expected constant header parameters to be of the form [<Header (key, value)>], but got more than two args"
            )

        let baseAddress =
            extractBaseAddress interfaceType.Attributes
            // We artificially insert a trailing slash because this is almost certainly
            // not meant to be an endpoint itself.
            |> Option.map insertTrailingSlash

        let basePath =
            extractBasePath interfaceType.Attributes
            // We artificially insert a trailing slash because this is almost certainly
            // not meant to be an endpoint itself.
            |> Option.map insertTrailingSlash

        let interfaceAllowsAnyStatusCode =
            allowsAnyStatusCode interfaceType.Attributes |> Option.defaultValue false

        let properties =
            interfaceType.Properties
            |> List.map (fun pi ->
                let headerInfo =
                    match extractHeaderInformation pi.Attributes with
                    | [ [ x ] ] -> x
                    | [ _ ] ->
                        failwith
                            "Expected exactly one Header parameter on the member, with exactly one arg; got one Header parameter with non-1-many args"
                    | [] ->
                        failwith
                            "Expected exactly one Header parameter on the member, with exactly one arg; got no Header parameters"
                    | _ ->
                        failwith
                            "Expected exactly one Header parameter on the member, with exactly one arg; got multiple Header parameters"

                headerInfo, pi
            )

        let nonPropertyMembers =
            let properties =
                properties |> List.map (fun (header, pi) -> header, pi.Identifier, pi.Type)

            interfaceType.Members
            |> List.map (fun mem ->
                let httpMethod, url = extractHttpInformation mem.Attributes

                let specificHeaders =
                    extractHeaderInformation mem.Attributes
                    |> List.map (fun l ->
                        match l with
                        | [ x ; y ] -> x, y
                        | _ ->
                            failwith
                                $"Expected Header attribute on member %s{mem.Identifier.idText} to have exactly two arguments."
                    )

                // As in RestEase, what the method says overrides what the interface says.
                let shouldEnsureSuccess =
                    allowsAnyStatusCode mem.Attributes
                    |> Option.defaultValue interfaceAllowsAnyStatusCode
                    |> not

                let returnType =
                    match mem.ReturnType with
                    | Task ty -> ty
                    | a -> failwith $"Method must return a generic Task; returned %+A{a}"

                if mem.IsMutable then
                    failwith $"mutable methods not supported (identifier: %+A{mem.Identifier})"

                if mem.IsInline then
                    failwith $"inline methods not supported (identifier: %+A{mem.Identifier})"

                let args =
                    match mem.Args with
                    | [ args ] ->
                        args.Args
                        |> List.map (fun arg ->
                            {
                                Attributes = arg.Attributes |> getHttpAttributes
                                IsOptional = arg.IsOptional
                                Id = arg.Id
                                Type = arg.Type
                            }
                        )
                    | [] -> failwith $"Expected %+A{mem.Identifier} to have tupled args, but it had no args."
                    | _ ->
                        failwith
                            $"Expected %+A{mem.Identifier} to have tupled args, but it was curried: %+A{mem.Args}."

                {
                    HttpMethod = httpMethod
                    UrlTemplate = url
                    TaskReturnType = returnType
                    Args = args
                    Identifier = mem.Identifier
                    EnsureSuccessHttpCode = shouldEnsureSuccess
                    BaseAddress = baseAddress
                    BasePath = basePath
                    Accessibility = mem.Accessibility
                    Headers = specificHeaders
                }
            )
            |> List.map (constructMember constantHeaders properties)

        let propertyMembers =
            properties
            |> List.map (fun (_, pi) ->
                SynExpr.createLongIdent' [ Ident.lowerFirstLetter pi.Identifier ]
                |> SynExpr.applyTo (SynExpr.CreateConst ())
                |> SynBinding.basic [ Ident.create "_" ; pi.Identifier ] []
                |> SynBinding.withReturnAnnotation pi.Type
                |> SynBinding.setInline pi.IsInline
                |> SynBinding.withAccessibility pi.Accessibility
                |> SynMemberDefn.memberImplementation
            )

        let members = propertyMembers @ nonPropertyMembers

        let docString =
            (if spec.ExtensionMethods then
                 "Extension methods"
             else
                 "Module")
            |> sprintf "%s for constructing a REST client."
            |> PreXmlDoc.create

        let interfaceImpl =
            SynExpr.ObjExpr (
                SynType.createLongIdent interfaceType.Name,
                None,
                Some range0,
                [],
                members,
                [],
                range0,
                range0
            )

        let headerArgs =
            properties
            |> List.map (fun (_, pi) ->
                SynPat.namedI (Ident.lowerFirstLetter pi.Identifier)
                |> SynPat.annotateType (SynType.funFromDomain (SynType.named "unit") pi.Type)
            )

        let clientCreationArg =
            SynPat.named "client"
            |> SynPat.annotateType (SynType.createLongIdent' [ "System" ; "Net" ; "Http" ; "HttpClient" ])

        let xmlDoc =
            if properties.IsEmpty then
                "Create a REST client."
            else
                "Create a REST client. The input functions will be re-evaluated on every HTTP request to obtain the required values for the corresponding header properties."
            |> PreXmlDoc.create

        let functionName = Ident.create "client"

        let pattern = SynLongIdent.createS "make"

        let returnInfo = SynType.createLongIdent interfaceType.Name

        let nameWithoutLeadingI =
            List.last interfaceType.Name
            |> _.idText
            |> fun s ->
                if s.StartsWith 'I' then
                    s.Substring 1
                else
                    failwith $"Expected interface type to start with 'I', but was: %s{s}"

        let createFunc =
            if spec.ExtensionMethods then
                let binding =
                    SynBinding.basic [ Ident.create "make" ] (headerArgs @ [ clientCreationArg ]) interfaceImpl
                    |> SynBinding.withXmlDoc xmlDoc
                    |> SynBinding.withReturnAnnotation returnInfo
                    |> SynMemberDefn.staticMember

                let componentInfo =
                    SynComponentInfo.create (Ident.create nameWithoutLeadingI)
                    |> SynComponentInfo.withDocString (PreXmlDoc.create "Extension methods for HTTP clients")

                let containingType =
                    SynTypeDefnRepr.augmentation ()
                    |> SynTypeDefn.create componentInfo
                    |> SynTypeDefn.withMemberDefns [ binding ]

                SynModuleDecl.createTypes [ containingType ]

            else
                SynBinding.basic [ Ident.create "make" ] (headerArgs @ [ clientCreationArg ]) interfaceImpl
                |> SynBinding.withXmlDoc xmlDoc
                |> SynBinding.withReturnAnnotation returnInfo
                |> SynModuleDecl.createLet

        let moduleName =
            if spec.ExtensionMethods then
                Ident.create (nameWithoutLeadingI + "HttpClientExtension")
            else
                Ident.create nameWithoutLeadingI

        let attribs =
            if spec.ExtensionMethods then
                [ SynAttribute.autoOpen ]
            else
                [ SynAttribute.compilationRepresentation ; SynAttribute.requireQualifiedAccess ]

        let modInfo =
            SynComponentInfo.create moduleName
            |> SynComponentInfo.withDocString docString
            |> SynComponentInfo.addAttributes attribs
            |> SynComponentInfo.setAccessibility interfaceType.Accessibility

        [
            for openStatement in opens do
                yield SynModuleDecl.openAny openStatement
            yield SynModuleDecl.nestedModule modInfo [ createFunc ]
        ]
        |> SynModuleOrNamespace.createNamespace ns

open Myriad.Core

/// Myriad generator that provides an HTTP client for an interface type using RestEase annotations.
[<MyriadGenerator("http-client")>]
type HttpClientGenerator () =

    interface IMyriadGenerator with
        member _.ValidInputExtensions = [ ".fs" ]

        member _.Generate (context : GeneratorContext) =
            let targetedTypes =
                MyriadParamParser.render context.AdditionalParameters
                |> Map.map (fun _ v -> v.Split '!' |> Array.toList |> List.map DesiredGenerator.Parse)

            let ast, _ =
                Ast.fromFilename context.InputFilename |> Async.RunSynchronously |> Array.head

            let types = Ast.getTypes ast

            let opens = AstHelper.extractOpens ast

            let namespaceAndTypes =
                types
                |> List.choose (fun (ns, types) ->
                    types
                    |> List.choose (fun typeDef ->
                        match SynTypeDefn.getAttribute typeof<HttpClientAttribute>.Name typeDef with
                        | None ->
                            let name = SynTypeDefn.getName typeDef |> List.map _.idText |> String.concat "."

                            match Map.tryFind name targetedTypes with
                            | Some desired ->
                                desired
                                |> List.tryPick (fun generator ->
                                    match generator with
                                    | DesiredGenerator.HttpClient arg ->
                                        let spec =
                                            {
                                                ExtensionMethods =
                                                    arg
                                                    |> Option.defaultValue
                                                        HttpClientAttribute.DefaultIsExtensionMethod
                                            }

                                        Some (typeDef, spec)
                                    | _ -> None
                                )
                            | _ -> None
                        | Some attr ->
                            let arg =
                                match SynExpr.stripOptionalParen attr.ArgExpr with
                                | SynExpr.Const (SynConst.Bool value, _) -> value
                                | SynExpr.Const (SynConst.Unit, _) -> HttpClientAttribute.DefaultIsExtensionMethod
                                | arg ->
                                    failwith
                                        $"Unrecognised argument %+A{arg} to [<%s{nameof HttpClientAttribute}>]. Literals are not supported. Use `true` or `false` (or unit) only."

                            let spec =
                                {
                                    ExtensionMethods = arg
                                }

                            Some (typeDef, spec)
                    )
                    |> function
                        | [] -> None
                        | ty -> Some (ns, ty)
                )

            let modules =
                namespaceAndTypes
                |> List.collect (fun (ns, types) ->
                    let opens = AstHelper.extractOpensForNamespace ns ast
                    types |> List.map (HttpClientGenerator.createModule opens ns)
                )

            Output.Ast modules
