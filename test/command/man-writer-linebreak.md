A line break must not end a list item:

```
% pandoc -t man
- aaa\
  bbb
- ccc
^D
.IP \(bu 2
aaa
.br
bbb
.IP \(bu 2
ccc
```
