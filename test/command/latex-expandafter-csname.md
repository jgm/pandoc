`\expandafter\def\csname name\endcsname` defines `\name` even when it is
already defined, as in TeX:

```
% pandoc -f latex -t native
\def\makeop#1{\expandafter\def\csname#1\endcsname{\mathop{\rm #1}}}
\makeop{Tr} \makeop{Tr}
$\Tr x$
^D
[ Para [ Math InlineMath "\\mathop{\\rm Tr}x" ] ]
```
