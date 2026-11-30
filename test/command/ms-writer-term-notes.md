Footnotes in definition list terms: the `.FS` must not be inside the
`.IP` tag, and the mark must be interpolated only once, so it is
formatted in a box first:

```
% pandoc -t ms
term[^1]
:   def

[^1]: note
^D
.box pandoc*fn1
.ev pandoc*fn1
\**
.br
.ev
.box
.chop pandoc*fn1
.IP "\f[B]term\*[pandoc*fn1]\f[R]" 3
def
.FS
note
.FE
.RS 3
.RE
```
