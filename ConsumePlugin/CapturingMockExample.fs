namespace SomeNamespace.CapturingMock

open System
open WoofWare.Myriad.Plugins

[<GenerateCapturingMock>]
type IPublicType =
    abstract Mem1 : foo : string * int -> string list
    abstract Mem2 : string -> int
    abstract Mem3 : x : int * ?ct : System.Threading.CancellationToken -> string

[<GenerateCapturingMock false>]
type IPublicTypeInternalFalse =
    abstract Mem1 : string * int -> string list
    abstract Mem2 : string -> int
    abstract Mem3 : x : int * ?ct : System.Threading.CancellationToken -> string

[<GenerateCapturingMock>]
type internal InternalType =
    abstract Mem1 : string * int -> unit
    abstract Mem2 : string -> int

[<GenerateCapturingMock>]
type private PrivateType =
    abstract Mem1 : string * int -> unit
    abstract Mem2 : string -> int

[<GenerateCapturingMock false>]
type private PrivateTypeInternalFalse =
    abstract Mem1 : string * int -> unit
    abstract Mem2 : string -> int

type private PrivateArgument =
    {
        Value : int
    }

[<GenerateCapturingMock>]
type private PrivateTypeWithPrivateArgument =
    abstract Mem1 : PrivateArgument -> int
    abstract Mem2 : PrivateArgument -> string -> int

[<GenerateCapturingMock>]
type VeryPublicType<'a, 'b> =
    abstract Mem1 : 'a -> 'b

[<GenerateCapturingMock>]
type Curried<'a> =
    abstract Mem1 : bar : int -> 'a -> string
    abstract Mem2 : int * string -> baz : 'a -> string
    abstract Mem3 : quux : (int * string) -> flurb : 'a -> string
    abstract Mem4 : (int * string) -> ('a * int) -> string
    abstract Mem5 : x : int * string -> ('a * int) -> string
    abstract Mem6 : int * string -> y : 'a * int -> string

[<GenerateCapturingMock>]
type TypeWithInterface =
    inherit IDisposable
    abstract Mem1 : string option -> string[] Async
    abstract Mem2 : unit -> string[] Async

[<GenerateCapturingMock>]
type TypeWithProperties =
    inherit IDisposable
    abstract Mem1 : string option -> string[] Async
    abstract Prop1 : int
    abstract Prop2 : unit Async

[<GenerateCapturingMock>]
type TypeWithAsyncDisposable =
    inherit IAsyncDisposable
    abstract Mem1 : string option -> string[] Async
    abstract Mem2 : unit -> string[] Async

[<GenerateCapturingMock>]
type TypeWithBothDisposables =
    inherit IDisposable
    inherit IAsyncDisposable
    abstract Mem1 : string -> int

[<GenerateCapturingMock>]
type TypeWithUnnamedTupledArgs =
    abstract Mem1 : int[] * string list -> int
    abstract Mem2 : (int * string) * bool -> string
    abstract Mem3 : (int -> string) * int -> string

[<GenerateCapturingMock>]
type TypeWithBacktickedMembers =
    abstract ``type`` : string -> int
    abstract ``curried member`` : ``an arg`` : int -> string -> string
    abstract ``a property`` : int
