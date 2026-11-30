`T}` at the start of a line would end a text block in a table:

```
% pandoc -t ms
| a | b |
|---|---|
| T} | x T} |
^D
.PP
.na
.TS
delim(@@) tab(	);
lb lb
l l.
T{
a
T}	T{
b
T}
_
T{
\&T}
T}	T{
x T}
T}
.TE
.ad
```
