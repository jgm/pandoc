The TOC entry and PDF bookmark for a heading must be on a single
line, so links are replaced by their text and notes are omitted:

```
% pandoc -t ms --toc -V pdf-engine=groff
# See [x](http://x.org) now[^1]

[^1]: note
^D
.SH 1
See \c
.pdfhref W -D "http://x.org" -A "\c" \
 -- "x"
\& now\**
.FS
note
.FE
.pdfhref O 1 "See x now"
.pdfhref M "see-x-now1"
.XS
.pdfhref L -D "see-x-now1" \
 -- "	See x now"
.XE
```
