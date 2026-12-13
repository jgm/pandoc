`\noindent` and the page-break commands take no argument, so a group
after them is kept:

```
% pandoc -f latex -t native
\noindent {\bf Keywords:} groups.

\newpage {\itshape After the break.}
^D
[ Para
    [ Span ( "" , [] , [] ) [ Strong [ Str "Keywords:" ] ]
    , Space
    , Str "groups."
    ]
, Para
    [ Span
        ( "" , [] , [] )
        [ Emph
            [ Str "After" , Space , Str "the" , Space , Str "break." ]
        ]
    ]
]
```
