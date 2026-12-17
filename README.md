# fortooxml

Office Open XML (OOXML) packages in Fortran: docx and xlsx files read and
patched without loss, pptx presentations read. A program changes the paragraphs, runs or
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

PowerPoint presentations (`pptx_open`) become slides of shapes in the same
model: frames, geometry, fills and outlines, pictures, groups, and text bodies
whose paragraphs and runs take PowerPoint's chain of text styles (the
presentation's default, the master's title, body or other style by level, the
master's and layout's placeholders, the shape's list style), with theme fonts,
scheme colours through the master's colour map, fitted text and slide numbers.

Excel workbooks (`xlsx_open`) become the model's sheets: cells with shared,
inline and cached formula values shown through their number formats (General,
decimals, thousands, percent, scientific, dates and times, sections for
negative numbers, literal text), cell styles (fonts, fills, borders,
alignment, wrapping), column widths and row heights in points as Excel
computes them from the default font's digit width, hidden rows and columns,
merged ranges, print areas and page setup.

Status: X1 and the reading part of X2 are done and build with gfortran and
LFortran. [PLAN.md](PLAN.md) gives the delivery order.

fortooxml is MIT licensed ([LICENSE](LICENSE)).
