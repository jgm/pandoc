```
% pandoc -f native -t gfm
[ Header 3 ("",[],[])
    [ Emph [Str "a", LineBreak, Str "b"]
    , Note [Para [Str "one", LineBreak, Str "two"]] ]
, Para [Str "plain", Note [Para [Str "one", LineBreak, Str "two"]]] ]
^D
### *a b*[^1]

plain[^2]

[^1]: one\
    two

[^2]: one\
    two
```

```
% pandoc -f native -t markdown --wrap=preserve
[ Header 1 ("",[],[])
    [ Str "a", SoftBreak, Str "b"
    , Note [Para [Str "one", SoftBreak, Str "two"]] ] ]
^D
# a b[^1]

[^1]: one
    two
```
