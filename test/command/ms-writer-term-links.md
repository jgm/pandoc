The tag of `.IP` must be on a single line, so links in definition
list terms (which are rendered with `.pdfhref` when a PDF engine is
used) are replaced by their text:

```
% pandoc -t ms -V pdf-engine=groff
[x](http://x.org) term
:   def
^D
.IP "\f[B]x term\f[R]" 3
def
.RS 3
.RE
```
