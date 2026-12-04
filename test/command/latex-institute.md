`\institute` is read as metadata, split at `\and` into a list, as
`\author` is.

```
% pandoc -f latex -t native -s
\documentclass{aa}
\title{T}
\author{A. One\inst{1} \and B. Two\inst{2}}
\institute
{INAF/IASF, via Gobetti 101, Bologna, Italy
\and Dr. Remeis-Sternwarte, Bamberg, Germany}
\begin{document}
Text.
\end{document}
^D
Pandoc
  Meta
    { unMeta =
        fromList
          [ ( "title" , MetaInlines [ Str "T" ] )
          , ( "author"
            , MetaList
                [ MetaInlines [ Str "A." , Space , Str "One" ]
                , MetaInlines [ Str "B." , Space , Str "Two" ]
                ]
            )
          , ( "institute"
            , MetaList
                [ MetaInlines
                    [ Str "INAF/IASF,"
                    , Space
                    , Str "via"
                    , Space
                    , Str "Gobetti"
                    , Space
                    , Str "101,"
                    , Space
                    , Str "Bologna,"
                    , Space
                    , Str "Italy"
                    ]
                , MetaInlines
                    [ Str "Dr."
                    , Space
                    , Str "Remeis-Sternwarte,"
                    , Space
                    , Str "Bamberg,"
                    , Space
                    , Str "Germany"
                    ]
                ]
            )
          ]
    }
  [ Para [ Str "Text." ] ]
```
