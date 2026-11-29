Links, images, and line breaks in headings would produce
multiple lines, which would break the `.SH` or `.SS` request,
so they are simplified:

```
% pandoc -t man
# See [the site](http://x.org) now

## Mail <me@x.org> or ![pic](http://x.org/a.png)
^D
.SH See the site now
.SS Mail me\(atx.org or pic
```

```
% pandoc -f native -t man
[Header 1 ("",[],[]) [Str "a",LineBreak,Str "b"]]
^D
.SH a b
```
