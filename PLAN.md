# fortooxml delivery plan

Tests generate their packages on the fly and compare round trips. The
repository holds no binary fixtures. LibreOffice in headless mode serves as an
external reader in tests only.

## X1: packages and XML

- [ ] Package read and write on fortzip: parts, relationships, content types.
- [ ] XML reader and writer that keeps every untouched byte, including
      namespaces, whitespace and unknown elements.

Acceptance: a generated package read and written without changes is
byte-identical, and LibreOffice opens it.

## X2: Word documents

- [ ] Content tree of paragraphs, runs, styles, tables and fields.
- [ ] Edits of paragraphs and runs, and tracked changes (`w:ins`, `w:del`).

Acceptance: an edit of one paragraph changes only that paragraph's XML, and a
tracked change shows in LibreOffice as a change to accept or reject.

## X3: spreadsheets

- [ ] Cells, shared strings, styles and formulas as text for fortsheet.

Acceptance: setting one cell changes only that cell and the cached values of
its dependents.

## Open

- Whether tx reads the docx content tree from fortooxml or keeps its own reader.
- pptx packages and their import into Typst decks.
