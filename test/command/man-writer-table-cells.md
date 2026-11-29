Table cells should not start with vertical space, which would
misalign the cells in a row:

```
% pandoc -t man
+-----+-----+
| a   | - b |
|     | - c |
| a2  |     |
+-----+-----+
^D
.PP
.TS
tab(@);
lw(5.8n) lw(5.8n).
T{
a
.sp
a2
T}@T{
.PD 0
.IP \(bu 2
b
.IP \(bu 2
c
.PD
T}
.TE
```
