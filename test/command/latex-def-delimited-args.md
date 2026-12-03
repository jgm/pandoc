A blank line ends a macro argument delimited by `\par`, as in TeX:

```
% pandoc -f latex -t native
\def\theorem #1. #2\par{\textbf{Theorem #1.} \emph{#2}\par}
\theorem 1. If x then y.

Next paragraph.
^D
[ Para
    [ Strong [ Str "Theorem" , Space , Str "1." ]
    , Space
    , Emph
        [ Str "If"
        , Space
        , Str "x"
        , Space
        , Str "then"
        , Space
        , Str "y."
        ]
    ]
, Para [ Str "Next" , Space , Str "paragraph." ]
]
```

As in TeX, the braces around a whole delimited argument are removed,
but not those of a group in it:

```
% pandoc -f latex -t native
\def\foo#1.{[#1]}
\foo If \ref{k} holds. \foo {\em a} b. \foo {c}.
^D
[ Para
    [ Str "[If"
    , Space
    , Link
        ( ""
        , []
        , [ ( "reference-type" , "ref" ) , ( "reference" , "k" ) ]
        )
        [ Str "[k]" ]
        ( "#k" , "" )
    , Space
    , Str "holds]"
    , Space
    , Str "["
    , Span ( "" , [] , [] ) [ Emph [ Str "a" ] ]
    , Space
    , Str "b]"
    , Space
    , Str "[c]"
    ]
]
```

The delimiter may begin inside a word, since in TeX each letter is a
token:

```
% pandoc -f latex -t native
\def\Y#1S{(#1)}
$\Y4S$ and \Y{10}S.
^D
[ Para
    [ Math InlineMath "(4)"
    , Space
    , Str "and"
    , Space
    , Str "(10)."
    ]
]
```
