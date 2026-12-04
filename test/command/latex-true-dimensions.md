The keyword `true` may come before the unit of a dimension.

```
% pandoc -f latex -t native
a\vskip1truecm b\hskip .7true cm c\kern 2 true pt d
^D
[ Para
    [ Str "a"
    , Space
    , Str "b"
    , Space
    , Str "c"
    , Space
    , Str "d"
    ]
]
```
