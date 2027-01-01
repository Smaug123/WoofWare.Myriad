namespace ConsumePlugin

open WoofWare.Myriad.Plugins

type Const<'a> =
    | Verbatim of 'a
    | String of string

type PairOpKind =
    | NormalSeq
    | ThenDoSeq

[<CreateCatamorphism "TreeCata">]
type Tree<'a, 'b> =
    | Const of Const<'a> * 'b
    | Pair of Tree<'a, 'b> * Tree<'a, 'b> * PairOpKind
    | Sequential of Tree<'a, 'b> list
    | Builder of Tree<'a, 'b> * TreeBuilder<'b, 'a>

and TreeBuilder<'b, 'a> =
    | Child of TreeBuilder<'b, 'a>
    | Parent of Tree<'a, 'b>

[<CreateCatamorphism "InternalTreeCata">]
type internal InternalTree =
    | Leaf of int
    | Branch of InternalTreeBranch

and internal InternalTreeBranch =
    {
        Left : InternalTree
        Right : InternalTree
    }

/// Only the representation of this type is internal, so the catamorphism can be public.
[<CreateCatamorphism "HiddenTreeCata">]
type HiddenTree =
    internal
    | Leaf of int
    | Branch of HiddenTreeBranch

and internal HiddenTreeBranch =
    {
        Left : HiddenTree
        Right : HiddenTree
    }

[<Measure>]
type side

/// The fields here have types which don't mention the union, and which aren't just names.
[<CreateCatamorphism "OtherFieldsCata">]
type OtherFields<'a> =
    | Leaf of int option * string[] * Map<string, 'a>
    | Function of (int -> string)
    | Tuple of (int * string) * name : string
    | Beside of Const<'a> * OtherFields<'a> * int option list
    | InRecord of OtherFieldsRecord<'a>
    | Anonymous of
        {|
            Value : int
        |} *
        area : float<side^2> *
        density : float<1 / side> *
        keys : System.Collections.Generic.Dictionary<string, int>.KeyCollection

and OtherFieldsRecord<'a> =
    {
        Rename : string -> string
        Pair : int * 'a
        Child : OtherFields<'a>
    }
