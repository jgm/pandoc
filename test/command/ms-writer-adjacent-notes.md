Adjacent footnotes are output in order:

```
% pandoc -t ms
Alpha[^a][^b] end.

[^a]: note A
[^b]: note B
^D
.LP
Alpha\**\**
.FS
note A
.FE
.FS
note B
.FE
end.
```
