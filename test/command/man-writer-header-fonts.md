Font changes in headings must keep the heading bold:

```
% pandoc -t man
# Foo **bar** baz `code` *it* qux
^D
.SH Foo \f[B]bar\f[B] baz \f[CB]code\f[B] \f[BI]it\f[B] qux
```
