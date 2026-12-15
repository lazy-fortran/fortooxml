# fortooxml delivery plan

Tests generate their packages on the fly and compare round trips. The
repository holds no binary fixtures. LibreOffice in headless mode and
[helpy](https://github.com/sloppy-org/helpy), the Go office tool whose `docx_*`,
`sheet_*` and `pptx_*` operations fortooxml takes over, serve as external
references in tests only.

Every operation is reachable four ways: the Fortran API, a C interface
(`bind(C)`, opaque integer handles, UTF-8 buffers, status codes, a header and
pkg-config file), the `fortoffice` command with `--json`, and MCP tools with
helpy's names and arguments. fortooxml depends on
[fortstd](https://github.com/lazy-fortran/fortstd) and
[fortzip](https://github.com/lazy-fortran/fortzip) only.

## X1: packages and XML

Depends on fortzip Z1 and fortstd D2.

- [x] Package read and write: parts, relationships, content types.
- [x] XML reader and writer that keeps every untouched byte, including
      namespaces, whitespace and unknown elements.

Acceptance: a generated package read and written without changes is
byte-identical, and LibreOffice opens it.

## X2: reading Word documents

- [x] Content tree: sections with page size and margins, paragraphs with
      styles and numbering, runs with direct formatting, tables with merged
      cells, inline and anchored images, hyperlinks, fields as their cached
      results, headers, footers, footnotes, comments.
- [x] Style resolution: document defaults, paragraph and character styles,
      table styles, direct formatting, in the order Word applies them.
- [ ] `info`, `read`, `outline`, `find`, `styles`, `tables` with helpy's output.
      `read` (body paragraphs with text and style) matches helpy's for the
      generated sample. Footnote and comment texts are not read yet.

Acceptance: for generated documents covering each element, `read` gives the
same text and `outline` the same headings as helpy's `docx_read` and
`docx_outline`.

## X3: editing Word documents

- [ ] Edits of paragraphs, runs and table cells, insertion and deletion of
      paragraphs, template rendering.
- [ ] Edits as tracked changes (`w:ins`, `w:del`).

Acceptance: an edit of one paragraph changes only that paragraph's XML, and a
tracked change shows in LibreOffice as a change to accept or reject.

## X4: spreadsheets

- [ ] Cells, shared strings, styles and formulas as text for fortsheet.

Acceptance: setting one cell changes only that cell and the cached values of
its dependents.

## X5: presentations

- [ ] Slides, layouts, text frames, notes, images and tables, with helpy's
      `pptx_*` operations.

Acceptance: helpy's pptx operations on generated decks give the same parts.

## Open

- Whether tx reads the docx content tree from fortooxml or keeps its own reader.
- Import of pptx decks into Typst decks.
