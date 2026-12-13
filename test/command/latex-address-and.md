\and in \address separates affiliations.

```
% pandoc -s -f latex -t native
\title{T}
\author{A}
\address{Mathematics \and Computer Science}
\begin{document}
\maketitle
\end{document}
^D
Pandoc
  Meta
    { unMeta =
        fromList
          [ ( "title" , MetaInlines [ Str "T" ] )
          , ( "author" , MetaList [ MetaInlines [ Str "A" ] ] )
          , ( "address"
            , MetaInlines
                [ Str "Mathematics"
                , LineBreak
                , Str "Computer"
                , Space
                , Str "Science"
                ]
            )
          ]
    }
  []
```
