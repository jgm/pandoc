The tag of `.TP` must be on a single line, so links in definition
list terms are replaced by their text:

```
% pandoc -t man
[x](http://x.org) term
:   def
^D
.TP
x term
def
```
