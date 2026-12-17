# fortpdf delivery plan

fortpdf depends on [fortstd](https://github.com/lazy-fortran/fortstd),
[fortzip](https://github.com/lazy-fortran/fortzip),
[fortimg](https://github.com/lazy-fortran/fortimg) and
[fortfont](https://github.com/lazy-fortran/fortfont). Tests check every file
with `qpdf --check` and compare renders by poppler or MuPDF, both opened as
references in tests only.

## D1: writer

Starts from tx's `src/fortpdf.f90`, the most complete of the existing writers.

- [x] Documents with pages of any size in points, content streams with
      paths, fills, strokes and clipping.
- [ ] Transforms and sizes in millimetres.
- [x] Images: JPEG passed through, RGBA pixels with alpha as a soft mask.
- [ ] PNG streams copied with their predictors, grey images.
- [x] TrueType fonts embedded as subsets with `ToUnicode`, so text can be
      selected and searched.
- [x] CFF-based OpenType fonts embedded as CID-keyed CFF subsets.

Acceptance: fortplot's PDF examples and fortscan's scanned documents come out
of fortpdf and pass `qpdf --check`, and their renders match the current files.

## D2: reading and splicing

- [ ] Parse existing PDFs (cross-reference tables and streams, object streams)
      and copy pages unchanged into a new document.

Acceptance: fortscan splices a scanned page into a generated digital PDF and
the unchanged pages keep their vector content.

## D3: consumers

- [ ] fortplot, fortscan and tx write through fortpdf and delete their own
      writers. FortShell exports notebooks through it instead of pdf-lib.
- [ ] Pages from FortUI's page runs, for fortoffice's export and printing.

Acceptance: no other PDF object writer remains in the stack.
