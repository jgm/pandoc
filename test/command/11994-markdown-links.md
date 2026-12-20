```
% pandoc -f native -t gfm
[ Para [ Link ("",[],[]) [Str "x"]
         ("https://example.test/?q=one&para;=two&n=3","Opens the \"spec\"") ]
, Para [ Image ("",[],[]) [Str "alt"]
         ("a b&amp;c","Read &amp; sign and &#0; or \\") ]
, Para [ Link ("",[],[]) [Str "x"] ("a?x=1&y=2","") ] ]
^D
[x](https://example.test/?q=one&amp;para;=two&n=3 "Opens the \"spec\"")

![alt](<a b&amp;amp;c> "Read &amp;amp; sign and &amp;#0; or \\")

[x](a?x=1&y=2)
```

```
% pandoc -f native -t commonmark --reference-links
[ Para [ Link ("",[],[]) [Str "x"] ("a&amp;b","A \"quote\" &amp; a \\") ]
, Para [ Image ("",[],[]) [Str "y"] ("c&#123;d","&#0;") ] ]
^D
[x]

![y]

  [x]: a&amp;amp;b "A \"quote\" &amp;amp; a \\"
  [y]: c&amp;#123;d "&amp;#0;"
```
