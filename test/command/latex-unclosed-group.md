```
% pandoc -f latex -t native
\documentclass{article}
\begin{document}
{\bfseries Bold.

{\itshape Italic.

\section{Section}
Text.
\end{document}
^D
[ Para [ Strong [ Str "Bold." ] ]
, Para [ Emph [ Str "Italic." ] ]
, Header 1 ( "section" , [] , [] ) [ Str "Section" ]
, Para [ Str "Text." ]
]
```

A group opened in the preamble stays open through the document, so a
macro defined in it is still defined there:

```
% pandoc -f latex -t native
\documentclass{article}
{\newcommand{\name}{Text}
\begin{document}
\name.
\end{document}
^D
[ Para [ Str "Text." ] ]
```

A group left open after an unknown command is not read as its argument:

```
% pandoc -f latex -t native
\documentclass{article}
\begin{document}
\foo {\bfseries Bold.

Text.
\end{document}
^D
[ Para [ Strong [ Str "Bold." ] ] , Para [ Str "Text." ] ]
```
