# fortodf

OpenDocument in Fortran: text documents (`.odt`) read into the common document
model of [fortdoc](https://github.com/lazy-fortran/fortdoc), so that
[fortoffice](https://github.com/lazy-fortran/fortoffice) lays them out, shows
and prints them with the same engine as Word documents.

```fortran
use fortodf
type(odt_t) :: d
type(status_t) :: st
call odt_open_file("report.odt", d, st)   ! d extends fortdoc's document_t
```

Read: paragraphs and headings with their styles resolved through their
parents and the default style (font sizes in percent of the parent's), spans,
collapsed whitespace and `text:s`, tabs, line breaks, links, page numbers,
lists with their labels (bullets, numbers in five formats with prefixes,
suffixes and shown levels) and indents (label alignment and the older
spacing), tables with column widths, spanned and covered cells, header rows,
cell borders, fills, padding and vertical alignment, footnotes and endnotes,
pictures and text frames (in the line or floating with their wrap), the page
layout of the first master page with its columns, header and footer, and
LibreOffice's layout switches from `settings.xml` (paragraph spacing as the
sum or the larger, tab stops from the indent).

## Tests

```sh
fpm test
```

The test builds a document in memory and checks the model: style
inheritance, whitespace, a footnote, a bullet with its indents, a spanned
cell, the page layout and the default tab stop. fortoffice compares its pages
of LibreOffice's test documents with LibreOffice's own.
