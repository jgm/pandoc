Table header cells are bold, and font changes in them keep bold:

```
% pandoc -t ms
| a `x` b | c |
|---|--:|
| d | e |
^D
.PP
.na
.TS
delim(@@) tab(	);
lb rb
l r.
T{
a \f[CB]x\f[B] b
T}	T{
c
T}
_
T{
d
T}	T{
e
T}
.TE
.ad
```
