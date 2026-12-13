A macro right after the `$` that opens math is expanded in math mode.

```
% pandoc -f latex -t native
\def\ho{\ifmmode H_0\else$H_0$\fi}
$\ho\approx 60$ and $$\ho$$ and \ho.
^D
[ Para
    [ Math InlineMath "H_0\\approx 60"
    , Space
    , Str "and"
    , Space
    , Math DisplayMath "H_0"
    , Space
    , Str "and"
    , Space
    , Math InlineMath "H_0"
    , Str "."
    ]
]
```
