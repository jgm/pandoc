A box drawn with rules, as an end-of-proof mark, is skipped, and the
contents of a `\vbox` that cannot be read as inlines are read as
blocks.  Rule specifications after `\hrule` and `\vrule` are skipped.

```
% pandoc -f latex -t native
Done.\hfill\vbox{\hrule height .2pt\hbox{\vrule width .2pt height 6pt
\vrule width .2pt}\hrule height .2pt}

\vbox{\hrule height0.6pt\hbox{\vrule height1.3ex width0.6pt\hskip0.8ex\vrule width0.6pt}\hrule height0.6pt}

\vbox{\begin{tabular}{c}a\end{tabular}}

A \vrule height 1ex width 2pt rule.

\hrule height 1pt
^D
[ Para [ Str "Done." ]
, Table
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
, Para [ Str "A" , Space , Str "rule." ]
, HorizontalRule
]
```
