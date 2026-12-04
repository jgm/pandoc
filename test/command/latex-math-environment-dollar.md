A `$` in a cell of a `tabular` or an `array` inside math starts math
(or text) of the cell's own, and does not end the outer math.

```
% pandoc -f latex -t native
$$\begin{tabular}{l}$f$\end{tabular}$$ and $x \begin{tabular}{c}$y$\end{tabular}$.
$$\left\{\begin{array}{c} \bullet\ $X$ is connected \end{array}\right.$$
^D
[ Para
    [ Math DisplayMath "\\begin{tabular}{l}$f$\\end{tabular}"
    , Space
    , Str "and"
    , Space
    , Math InlineMath "x \\begin{tabular}{c}$y$\\end{tabular}"
    , Str "."
    , SoftBreak
    , Math
        DisplayMath
        "\\left\\{\\begin{array}{c} \\bullet\\ $X$ is connected \\end{array}\\right."
    ]
]
```
