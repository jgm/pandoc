The contents of `\centerline` are read as blocks when they cannot be
read as inlines.

```
% pandoc -f latex -t native
\centerline{\begin{tabular}{c}a\end{tabular}}

\centerline{\parbox[c]{5in}{Some text.}}

\centerline{Inline text.}
^D
[ Div
    ( "" , [ "center" ] , [] )
    [ Table
        ( "" , [] , [] )
        (Caption Nothing [])
        [ ( AlignCenter , ColWidthDefault ) ]
        (TableHead ( "" , [] , [] ) [])
        [ TableBody
            ( "" , [] , [] )
            (RowHeadColumns 0)
            []
            [ Row
                ( "" , [] , [] )
                [ Cell
                    ( "" , [] , [] )
                    AlignDefault
                    (RowSpan 1)
                    (ColSpan 1)
                    [ Plain [ Str "a" ] ]
                ]
            ]
        ]
        (TableFoot ( "" , [] , [] ) [])
    ]
, Div
    ( "" , [ "center" ] , [] )
    [ Para [ Str "Some" , Space , Str "text." ] ]
, Para [ Str "Inline" , Space , Str "text." ]
]
```
