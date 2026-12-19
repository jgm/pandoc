A reference to a note that doesn't exist yields an empty note
and a warning for each reference:

```
% pandoc -f html -t native
<p>a<a href="#n1" role="doc-noteref">1</a> b<a href="#n2" role="doc-noteref">2</a> c<a href="#n2" role="doc-noteref">2</a></p>
<p>more</p>
<section role="doc-endnotes"><ol><li id="n1"><p>one</p></li></ol></section>
^D
2> [WARNING] Reference not found for 'n2' at input line 1 column 45
2> [WARNING] Reference not found for 'n2' at input line 1 column 45
[ Para
    [ Str "a"
    , Note [ Para [ Str "one" ] ]
    , Space
    , Str "b"
    , Note []
    , Space
    , Str "c"
    , Note []
    ]
, Para [ Str "more" ]
]
```
