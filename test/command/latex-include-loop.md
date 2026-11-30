A recursive `\input` terminates with an error:

```
% pandoc -f latex -t native command/latex-include-loop.tex 2>&1
^D
Include file loop at "command/latex-include-loop.tex" (line 1, column 35)
=> 64
```
