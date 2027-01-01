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
