`T}` at the start of a line would end a text block in a table:

```
% pandoc -t man
| a | b |
|---|---|
| T} | x T} |
^D
.PP
.TS
tab(@);
lb lb
l l.
T{
a
T}@T{
b
T}
_
T{
\&T}
T}@T{
x T}
T}
.TE
```
