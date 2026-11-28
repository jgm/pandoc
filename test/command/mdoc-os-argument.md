```
% pandoc -f mdoc -t native
.Dd January 1, 2024
.Dt FOO 1
.Os Debian
.Sh NAME
.Nm foo
.Nd do things
^D
[ Header 1 ( "" , [] , [] ) [ Str "NAME" ]
, Para
    [ Code ( "" , [] , [] ) "foo"
    , Str ""
    , Space
    , Str "\8212"
    , Space
    , Str "do"
    , Space
    , Str "things"
    ]
]
```

```
% pandoc -f mdoc -t native
.Dd January 1, 2024
.Dt FOO 3
.Os "Openwall Project"
.Sh NAME
.Nm foo
.Nd do things
^D
[ Header 1 ( "" , [] , [] ) [ Str "NAME" ]
, Para
    [ Code ( "" , [] , [] ) "foo"
    , Str ""
    , Space
    , Str "\8212"
    , Space
    , Str "do"
    , Space
    , Str "things"
    ]
]
```
