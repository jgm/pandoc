A stray end tag for a block element inside `q` or a span-like
element shouldn't cause a parse error; these are handled like
other inline elements, e.g. `em`:

```
% pandoc -f html -t native
<p>a <q>b</h1> c</p>
^D
[ Plain [ Str "a" ]
, Plain [ Str "b" ]
, Plain [ Str "c" ]
]
```

```
% pandoc -f html -t native
<p>a <abbr>b</td> c</p>
^D
[ Plain [ Str "a" ]
, Plain [ Str "b" ]
, Plain [ Str "c" ]
]
```
