```
% pandoc -f latex -t native -s
\documentclass{aastex}
\begin{document}
\title{Title}
\author{A. One}
\affil{First Institute}

\and

\author{B. Two \and C. Three}
\affil{Second Institute}

Text.
\end{document}
^D
Pandoc
  Meta
    { unMeta =
        fromList
          [ ( "title" , MetaInlines [ Str "Title" ] )
          , ( "author"
            , MetaList
                [ MetaInlines [ Str "A." , Space , Str "One" ]
                , MetaInlines [ Str "B." , Space , Str "Two" ]
                , MetaInlines [ Str "C." , Space , Str "Three" ]
                ]
            )
          ]
    }
  [ Para [ Str "Text." ] ]
```

```
% pandoc -f latex+raw_tex -t native
\author{A. One}

\and

Text.
^D
[ RawBlock (Format "latex") "\\and" , Para [ Str "Text." ] ]
```
