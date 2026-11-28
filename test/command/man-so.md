Definitions in included files are available after the `.so`,
and recursive includes are detected:

```
% pandoc -f man -t native
.so command/man-so-defs.man
.so command/man-so-loop.man
\*(Zz
.Yy bold
^D
2> [WARNING] Circular reference 'command/man-so-loop.man' at command/man-so-loop.man line 1 column 1
[ Para
    [ Str "loop"
    , Space
    , Str "zork"
    , Space
    , Strong [ Str "bold" ]
    ]
]
```
