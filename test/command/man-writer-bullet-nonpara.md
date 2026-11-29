A bullet list item that doesn't start with a paragraph:

```
% pandoc -t man
- ~~~
  code
  ~~~
- normal
^D
.IP \(bu 2
.RS 2
.IP
.EX
code
.EE
.RE
.IP \(bu 2
normal
```
