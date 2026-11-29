Consecutive blank lines in highlighted code are preserved:

```
% pandoc -t man
~~~ c
a


b
~~~
^D
.IP
.EX
a


b
.EE
```
