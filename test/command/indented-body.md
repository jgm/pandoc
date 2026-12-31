An indented body in the template should not add spaces to code:

```
% pandoc -t html --template command/indented-body.html
~~~ haskell
main = do
  print 1
~~~

    plain
      code
^D
<main>
    <div class="sourceCode" id="cb1"><pre
    class="sourceCode haskell"><code class="sourceCode haskell"><span id="cb1-1"><a href="#cb1-1" aria-hidden="true" tabindex="-1"></a>main <span class="ot">=</span> <span class="kw">do</span></span>
<span id="cb1-2"><a href="#cb1-2" aria-hidden="true" tabindex="-1"></a>  <span class="fu">print</span> <span class="dv">1</span></span></code></pre></div>
    <pre><code>plain
  code</code></pre>
</main>
```
