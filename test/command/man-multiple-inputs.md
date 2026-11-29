Definitions in one input file are available in the next:

```
% pandoc -f man -t native command/man-so-defs.man command/man-uses-defs.man
^D
[ Para [ Str "zork" , Space , Strong [ Str "bold" ] ] ]
```
