A `w:tblGrid` may have fewer `w:gridCol`s than the rows of the table need
(here two, where the rows have three columns). Cells beyond the grid used
to be dropped. The table is now sized to its widest row, and since the grid
does not account for all the columns, every column gets the default width.

```
% pandoc command/12312-docx-table-grid-too-narrow.docx -t html
^D
<table>
<tbody>
<tr>
<td>a</td>
<td>b</td>
<td>c</td>
</tr>
<tr>
<td colspan="2">d</td>
<td>e</td>
</tr>
</tbody>
</table>
```
