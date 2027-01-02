Figure float with caption at the figure level.

```
% pandoc -f native -t rst
[Figure ("fig-id",[],[]) (Caption Nothing [Para [Str "Caption"]]) [Para [Image ("",[],[]) [] ("foo.png", "fig:")]]]

^D
.. figure:: foo.png
   :name: fig-id
   :alt: fig:

   Caption
```

Options are not wrapped, and the alt text has no markup or notes.

```
% pandoc -f markdown -t rst
![A *long* caption that needs more than one line when it is written at the default width.[^1]](foo.png){#a-rather-long-identifier-that-does-not-fit-on-the-same-line-as-the-option}

[^1]: Note.
^D
.. figure:: foo.png
   :name: a-rather-long-identifier-that-does-not-fit-on-the-same-line-as-the-option
   :alt: A long caption that needs more than one line when it is written at the default width.

   A *long* caption that needs more than one line when it is written at
   the default width. [1]_

.. [1]
   Note.
```

This includes line breaks in the alt text itself.

```
% pandoc -f markdown -t rst
![Energy $E = mc^2
+ x$ over time](foo.png){width=2in}
^D
.. figure:: foo.png
   :alt: Energy E = mc^2 + x over time
   :width: 2in

   Energy :math:`E = mc^2
   + x` over time
```

There is only one name if both the figure and the image have an
identifier.

```
% pandoc -f html -t rst
<figure id="fig-id"><img id="img-id" src="foo.png" alt="Alt" width="50"><figcaption>Caption</figcaption></figure>
^D
.. figure:: foo.png
   :name: fig-id
   :alt: Alt
   :width: 50px

   Caption
```
