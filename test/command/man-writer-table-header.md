Table header cells are bold, and font changes in them keep bold:

```
% pandoc -t man
| a `x` b | c |
|---|--:|
| d | e |
^D
.PP
.TS
tab(@);
lb rb
l r.
T{
a \f[CB]x\f[B] b
T}@T{
c
T}
_
T{
d
T}@T{
e
T}
.TE
```
