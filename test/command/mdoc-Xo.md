```
% pandoc -f mdoc -t native
Given twice
.Xo ( Fl CC ) Xc
disables echo.
Either
.Xo
.Ar user No @
.Ar host
or an URI
.Xc .
^D
[ Para
    [ Str "Given"
    , Space
    , Str "twice"
    , Space
    , Str "("
    , Code ( "" , [ "Fl" ] , [] ) "-CC"
    , Str ")"
    , Space
    , Str "disables"
    , Space
    , Str "echo."
    , Space
    , Str "Either"
    , Space
    , Code ( "" , [ "variable" ] , [] ) "user"
    , Space
    , Str "@"
    , Space
    , Code ( "" , [ "variable" ] , [] ) "host"
    , Space
    , Str "or"
    , Space
    , Str "an"
    , Space
    , Str "URI."
    ]
]
```
