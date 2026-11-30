Cells spanning rows and columns.  The line length in a cell
spanning columns is the sum of their widths:

```
% pandoc -t ms
+---+---+---+
| a     | b |
+===+===+===+
| c | d | e |
+   +---+---+
|   | f     |
+---+---+---+
^D
.PP
.na
.nr LLold \n[LL]
.TS
delim(@@) tab(	);
lbw(3.9n) s lbw(3.9n)
lw(3.9n) lw(3.9n) lw(3.9n)
^ lw(3.9n) s.
T{
a
T}	T{
b
T}
_
T{
.nr LL 3.9n
c
T}	T{
.nr LL 3.9n
d
T}	T{
.nr LL 3.9n
e
T}
	T{
.nr LL 7.8n
f
T}
.TE
.nr LL \n[LLold]
.ad
```
