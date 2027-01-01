```
% pandoc -f native -t gfm
[ Para [Str "---"]
, Para [Str "-----"]
, Para [Str "--", Space, Str "--"]
, Para [Str "Lead", LineBreak, Str "---", Space, Str "---"]
, Para [Str "Lead", LineBreak, Str "--"]
, Para [Str "Lead", LineBreak, Str "==="]
, Para [Str "---", Space, Str "text", LineBreak, Str "a=b"] ]
^D
\---

\-----

\-- --

Lead\
\--- ---

Lead\
\--

Lead\
\===

--- text\
a=b
```

```
% pandoc -f native -t commonmark --columns=6
[ Para [Str "hello", Space, Str "==="]
, Para [Str "hello", Space, Str "="]
, Para [Str "hello", Space, Str "---"]
, Para [Str "hello", Space, Str "-"]
, Para [Str "hello", Space, Str "--", Space, Str "--"]
, Para [Str "abc", Space, Str "===", Space, Str "def"]
, Para [Str "---", Space, Str "text"]
, Para [Str "hello", Space, Str "world"] ]
^D
hello ===

hello =

hello ---

hello -

hello -- --

abc ===
def

--- text

hello
world
```

```
% pandoc -f native -t plain --columns=6
[Para [Str "hello", Space, Str "==="]]
^D
hello
===
```

```
% pandoc -f native -t markdown --wrap=preserve
[ Para [Str "Lead", SoftBreak, Str "="]
, Para [Str "Lead", LineBreak, Str "==="] ]
^D
Lead
\=

Lead\
\===
```
