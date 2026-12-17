# fortooxml

Office Open XML (OOXML) packages in Fortran: docx and xlsx files read and
patched without loss, pptx later. A program changes the paragraphs, runs or
cells it means to change, and every other part of the package stays
byte-identical. Changes
can be written as Word tracked changes. fortooxml builds on
[fortzip](https://github.com/lazy-fortran/fortzip) and has no UI.

```fortran
use fortooxml
type(docx_t) :: d
type(status_t) :: st
call docx_open_file("report.docx", d, st)
do k = 1, size(d%body)                      ! paragraphs and tables in order
    if (d%blocks(d%body(k))%kind == BLOCK_PARA) &
        print '(a)', docx_para_text(d, d%blocks(d%body(k))%index)
end do
```

A Word document is read into the common document model of
[fortdoc](https://github.com/lazy-fortran/fortdoc): `docx_t` extends its
`document_t` with the package, styles and numbering, and equations become
[fortmath](https://github.com/lazy-fortran/fortmath) math lists. Every
paragraph and run carries its effective properties (document defaults,
styles, numbering and direct formatting combined as Word does) and its element
in the part's XML as an anchor, so an edit can patch exactly that element with
`xml_serialize(doc, patches)` and save the package with every other part
copied unchanged (`package_replace`, `package_save`). `ooxml_sample` generates
a document with every element the reader handles, for tests.

Status: X1 and the reading part of X2 are done and build with gfortran and
LFortran. [PLAN.md](PLAN.md) gives the delivery order.

fortooxml is MIT licensed ([LICENSE](LICENSE)).
