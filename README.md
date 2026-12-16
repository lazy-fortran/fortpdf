# fortpdf

PDF in Fortran: writing vector pages with text, paths and images, embedding
fonts, and splicing pages of existing PDFs, without C libraries. It builds
with gfortran and LFortran, so the same code runs natively and in WebAssembly.

One writer replaces the copies in the stack:

| Today | Moves here |
|---|---|
| [tx](https://github.com/lazy-fortran/tx) `src/fortpdf.f90` and its Cairo PDF path | object table, cross-reference table, content streams, PNG and Type 1 embedding |
| [fortplot](https://github.com/lazy-fortran/fortplot) PDF backend | vector plots |
| [fortscan](https://github.com/lazy-fortran/fortscan) `scan_pdf`, `scan_pdf_edit` | scanned pages at exact physical size, splicing signature pages into digital PDFs |
| FortShell's pdf-lib | notebook export |

fortoffice exports and prints through it as well. Pages come from the
[fortgfx](https://github.com/lazy-fortran/fortgfx) scene or from FortUI's page
runs, so a screen view and its PDF are drawn from the same data.

Status: the writer (D1) makes pages with rectangles, lines, paths, clipping,
text and images. TrueType fonts are embedded as subsets with `ToUnicode`, so
text can be selected and searched. [PLAN.md](PLAN.md) gives the delivery
order.

fortpdf is MIT licensed ([LICENSE](LICENSE)).
