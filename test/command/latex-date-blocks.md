The date is read as blocks when it cannot be read as inlines.

```
% pandoc -f latex -t native -s
\documentclass{article}
\date{\begin{flushleft}
Version 1\\
4 December 2026
\end{flushleft}}
\begin{document}
Text.
\end{document}
^D
Pandoc
  Meta
    { unMeta =
        fromList
          [ ( "date"
            , MetaBlocks
                [ Div
                    ( "" , [ "flushleft" ] , [] )
                    [ Para
                        [ Str "Version"
                        , Space
                        , Str "1"
                        , LineBreak
                        , Str "4"
                        , Space
                        , Str "December"
                        , Space
                        , Str "2026"
                        ]
                    ]
                ]
            )
          ]
    }
  [ Para [ Str "Text." ] ]
```

```
% pandoc -f latex -t native -s
\documentclass{article}
\date{4 December 2026}
\begin{document}
Text.
\end{document}
^D
Pandoc
  Meta
    { unMeta =
        fromList
          [ ( "date"
            , MetaInlines
                [ Str "4"
                , Space
                , Str "December"
                , Space
                , Str "2026"
                ]
            )
          ]
    }
  [ Para [ Str "Text." ] ]
```
