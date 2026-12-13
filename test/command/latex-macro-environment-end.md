```
% pandoc -f latex -t native
\def\proof{\emph{Proof.} }
\begin{proof}
Trivial.
\end{proof}

After.
^D
[ Para
    [ Emph [ Str "Proof." ] , SoftBreak , Str "Trivial." ]
, Para [ Str "After." ]
]
```

When only `\endproof` is defined, `proof` is not an environment defined
as a macro, and `\end{proof}` still ends it.

```
% pandoc -f latex -t native
\renewcommand\endproof{\hfill$\Box$}
\begin{proof}
Trivial.
\end{proof}

After.
^D
[ Div
    ( "" , [ "proof" ] , [] )
    [ Para
        [ Emph [ Str "Proof." ]
        , Space
        , Str "Trivial."
        , Str "\160\9723"
        ]
    ]
, Para [ Str "After." ]
]
```
