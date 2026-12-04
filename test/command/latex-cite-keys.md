A citation key may contain any character but a comma, a space or a
brace, and braces around a whole key are removed, as in LaTeX.

```
% pandoc -f latex -t native
\cite{{a},{b}} \cite{YbB$_{12}$-1} \cite{a>b,c|d,e<f}
^D
[ Para
    [ Cite
        [ Citation
            { citationId = "a"
            , citationPrefix = []
            , citationSuffix = []
            , citationMode = NormalCitation
            , citationNoteNum = 0
            , citationHash = 0
            }
        , Citation
            { citationId = "b"
            , citationPrefix = []
            , citationSuffix = []
            , citationMode = NormalCitation
            , citationNoteNum = 0
            , citationHash = 0
            }
        ]
        [ RawInline (Format "latex") "\\cite{{a},{b}}" ]
    , Space
    , Cite
        [ Citation
            { citationId = "YbB$_{12}$-1"
            , citationPrefix = []
            , citationSuffix = []
            , citationMode = NormalCitation
            , citationNoteNum = 0
            , citationHash = 0
            }
        ]
        [ RawInline (Format "latex") "\\cite{YbB$_{12}$-1}" ]
    , Space
    , Cite
        [ Citation
            { citationId = "a>b"
            , citationPrefix = []
            , citationSuffix = []
            , citationMode = NormalCitation
            , citationNoteNum = 0
            , citationHash = 0
            }
        , Citation
            { citationId = "c|d"
            , citationPrefix = []
            , citationSuffix = []
            , citationMode = NormalCitation
            , citationNoteNum = 0
            , citationHash = 0
            }
        , Citation
            { citationId = "e<f"
            , citationPrefix = []
            , citationSuffix = []
            , citationMode = NormalCitation
            , citationNoteNum = 0
            , citationHash = 0
            }
        ]
        [ RawInline (Format "latex") "\\cite{a>b,c|d,e<f}" ]
    ]
]
```
