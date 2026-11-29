A bullet list item that doesn't start with a paragraph:

```
% pandoc -t ms
- ~~~
  code
  ~~~
- normal
^D
.IP \(bu 3
.RS 3
.IP
.nf
\f[C]
code
\f[]
.fi
.RE
.IP \(bu 3
normal
```
