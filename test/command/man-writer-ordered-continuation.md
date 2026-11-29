Continuation paragraphs in ordered list items are indented as
much as the item text:

```
% pandoc -t man
1. first

   second
2. two
^D
.IP "1." 3
first
.RS 3
.PP
second
.RE
.IP "2." 3
two
```
