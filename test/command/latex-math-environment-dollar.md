A `$` in an environment inside math, such as a `tabular` cell, does not
end the math.

```
% pandoc -f latex -t native
$$\begin{tabular}{l}$f$\end{tabular}$$ and $x \begin{tabular}{c}$y$\end{tabular}$.
^D
[ Para
    [ Math DisplayMath "\\begin{tabular}{l}$f$\\end{tabular}"
    , Space
    , Str "and"
    , Space
    , Math InlineMath "x \\begin{tabular}{c}$y$\\end{tabular}"
    , Str "."
    ]
]
```
