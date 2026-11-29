Cells spanning rows and columns:

```
% pandoc -t man
+---+---+---+
| a     | b |
+===+===+===+
| c | d | e |
+   +---+---+
|   | f | g |
+---+---+---+
^D
.PP
.TS
tab(@);
lbw(3.9n) s lbw(3.9n)
lw(3.9n) lw(3.9n) lw(3.9n)
^ lw(3.9n) lw(3.9n).
T{
a
T}@T{
b
T}
_
T{
c
T}@T{
d
T}@T{
e
T}
@T{
f
T}@T{
g
T}
.TE
```
