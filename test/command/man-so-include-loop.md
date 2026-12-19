A recursive `.so` in an input file terminates with a warning:

```
% pandoc -f man -t native command/man-so-loop.man
^D
2> [WARNING] Circular reference 'command/man-so-loop.man' at command/man-so-loop.man line 1 column 1
[ Para [ Str "loop" , Space , Str "loop" ] ]
```
