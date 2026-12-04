The contents of a text font command are read as blocks when they
cannot be read as inlines, with the formatting applied to their text.

```
% pandoc -f latex -t native
\textit{Let $G$ act freely.
\begin{enumerate}
\item First.
\end{enumerate}}

Theorem. \emph{(Main Theorem)
\begin{enumerate}
\item First.
\end{enumerate}
In particular, this holds.}

\textbf{\begin{large}Survival probability.\end{large}}

\textit{Inline text.}
^D
[ Para
    [ Emph
        [ Str "Let"
        , Space
        , Math InlineMath "G"
        , Space
        , Str "act"
        , Space
        , Str "freely."
        ]
    ]
, OrderedList
    ( 1 , DefaultStyle , DefaultDelim )
    [ [ Para [ Emph [ Str "First." ] ] ] ]
, Para [ Str "Theorem." ]
, Para [ Emph [ Str "(Main" , Space , Str "Theorem)" ] ]
, OrderedList
    ( 1 , DefaultStyle , DefaultDelim )
    [ [ Para [ Emph [ Str "First." ] ] ] ]
, Para
    [ Emph
        [ Str "In"
        , Space
        , Str "particular,"
        , Space
        , Str "this"
        , Space
        , Str "holds."
        ]
    ]
, Div
    ( "" , [ "large" ] , [] )
    [ Para
        [ Strong [ Str "Survival" , Space , Str "probability." ] ]
    ]
, Para [ Emph [ Str "Inline" , Space , Str "text." ] ]
]
```
