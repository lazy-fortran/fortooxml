# fortooxml

Office Open XML (OOXML) packages in Fortran: docx and xlsx files read and
patched without loss, pptx later. A program changes the paragraphs, runs or
cells it means to change, and every other part of the package stays
byte-identical. Changes
can be written as Word tracked changes. fortooxml builds on
[fortzip](https://github.com/lazy-fortran/fortzip) and has no UI.

Status: design. [PLAN.md](PLAN.md) gives the delivery order. There is no code
yet.

fortooxml is MIT licensed ([LICENSE](LICENSE)).
