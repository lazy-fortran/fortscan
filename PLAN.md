# fortscan implementation plan

Pure-Fortran multi-page document scanner and PDF assembly tool in the
`lazy-fortran` stack. Built on `fortui`, `fortpix`, `fortimg` and `fortzip`
with zero C imaging, PDF or scanner libraries at build time.

## Goals

- Acquire pages directly from network scanners via eSCL (AirScan) over HTTP/HTTPS,
  with manual URI entry, local mDNS discovery (`_uscan._tcp`, `_uscans._tcp`)
  and an optional `scanimage` fallback for USB-only devices.
- Import existing images (JPEG, PNG) and assemble multi-page documents from
  flatbed, simplex ADF or manual-duplex stacks.
- Produce print-clean, compact multi-page PDFs with exact physical page scaling
  (A4, Letter or custom mm), uniform white paper, deep black text and intact
  coloured ink and stamps.
- Splice scanned signature pages into an existing digital PDF without
  rasterising the unchanged vector pages.

## Shared-library boundaries

| Package | Responsibility |
|---|---|
| `fortpix` | Reusable document-image filters: illumination normalisation, chroma-preserving black/white point calibration, auto-deskew, quad/perspective dewarp, bleed-through suppression, adaptive B&W |
| `fortimg` | JPEG and PNG decode/encode (existing) |
| `fortzip` | Flate/zlib compression for PDF streams (existing) |
| `fortui` | Vulkan/CPU window, controls, preview canvas, file chooser (existing), application shell (FortUI U4) |
| `fortweb` | HTTP client and mDNS discovery, moved there from fortui and fortscan |
| `fortpdf` | PDF writing and splicing, moved there from fortscan and shared with fortplot, tx and fortoffice |
| `fortscan` | Multi-page document model, eSCL scanner client, CLI and GUI |

Generic raster filters land in `fortpix` so both `fortphoto` and `fortscan`
benefit. `fortphoto` stays focused on single-photo editing and printing.

## Document processing pipeline

Every page carries a non-destructive edit record applied to its raw scan, with
fast preview on screen and full-resolution rendering on export. Document-wide
defaults apply to all pages and can be overridden per page.

1. **Orientation and geometry**
   - Quarter turns, flip and sub-degree auto-deskew (projection-profile variance
     or Hough peak over `[-10°, +10°]`, bicubic resampling via `fortpix`).
   - Optional page-edge quadrilateral detection and projective dewarp for
     crooked flatbed or camera captures.
   - Exact physical scaling and margin crop to target paper size (default A4:
     `595.28 x 841.89 pt`, `2480 x 3508 px` at 300 dpi) so scanned pages match
     digital pages 1:1.
2. **Illumination, black point and white point**
   - Smooth background estimation (large-radius blur or morphological closing on
     luminance) divided out of the image to remove scanner edge shadows and
     uneven paper tone.
   - Automatic black-point and white-point calibration from the luminance
     histogram (paper peak mapped to 255, text-ink dark tail mapped to 0) with
     manual sliders and a soft white-point knee to suppress duplex
     bleed-through.
   - **Colour-preserving document mode (default for contracts):** rescale
     luminance while preserving chromaticity so paper becomes pure white (`255`),
     printed text becomes crisp black, and blue pen signatures or red company
     stamps retain their hue and saturation.
   - **Grayscale and B&W modes:** clean 8-bit grayscale and adaptive Sauvola/Otsu
     1-bit binarisation for pure-text archival scans.
3. **Sharpening and compression**
   - Mild unsharp masking via `fortpix` after deskew/resampling.
   - Per-page PDF stream encoding: `/DCTDecode` (tuned JPEG quality via
     `fortimg`) for colour/grayscale pages and `/FlateDecode` (via `fortzip`)
     for 1-bit or lossless pages, keeping multi-page contracts small and sharp.

## Delivery stages and verification gates

Each stage is complete only when its independent verification gate passes.

Status: the gates of stages 1-4 pass as `test_pack`, `test_escl`, `test_gui`
and `test_splice`. Splicing uses the pure-Fortran incremental updater
directly. Open: a live page capture from the Canon TS8700. Capabilities and
discovery work against it, but the device aborts jobs with
`JobCanceledAtDevice`.

### Stage 1 — Headless core, `fortpix` document filters and PDF writer

- Add document-processing procedures to `fortpix` (background normalisation,
  chroma-preserving black/white point levels, auto-deskew, exact-DPI paper fit).
- Implement a pure-Fortran PDF 1.7 writer in `fortscan` supporting multi-page
  object trees, exact `MediaBox` in points, `/DCTDecode` and `/FlateDecode`
  image streams and document metadata.
- Provide a headless CLI (`fortscan pack`) to clean and pack one or more PNG/JPEG
  pages into a single PDF with `--paper a4|letter`, `--dpi 300`,
  `--mode color|gray|bw`, `--auto-levels`, `--black`, `--white` and `--deskew`.
- **Gate:** Synthetic skewed and unevenly lit test pages containing black text,
  blue signature strokes and a red stamp are processed and packed to a multi-page
  PDF. Independent verification with `qpdf --check`, `pdfinfo` (exact page count
  and `595.28 x 841.89 pts` A4 `MediaBox`) and `pdftoppm` round-trip confirms
  uniform white background (`>= 252`), crisp dark ink (`<= 25`), preserved
  blue/red chroma and residual skew `< 0.3°`.

### Stage 2 — Native eSCL (AirScan) scanner client

- Implement an eSCL client in Fortran over `fortui`'s HTTP/socket layer
  (supporting both plain HTTP and HTTPS/TLS where required by the scanner).
- Parse `/eSCL/ScannerCapabilities` XML (platen vs ADF sources, resolutions,
  colour modes, scan region bounds in 1/300 in).
- Submit `/eSCL/ScanJobs` and stream pages from
  `/eSCL/ScanJobs/<id>/NextDocument` (handling `201 Created`, `200 OK`,
  `404`/`503` end-of-job and busy retries).
- Discover local network scanners via mDNS (`_uscan._tcp`, `_uscans._tcp`) and
  allow explicit `--scanner <uri>` configuration plus an optional `scanimage`
  subprocess adapter for USB-only scanners.
- **Gate:** Automated tests against a local mock eSCL HTTP server covering
  platen single-page, ADF multi-page and retry/error paths, plus a live hardware
  smoke test against the Canon TS8700 (`192.168.178.32`).

### Stage 3 — Multi-page `fortui` GUI

- Page-strip sidebar with thumbnails, keyboard/mouse reorder, delete, quarter
  turns and manual-duplex interleave (scan odd pages, flip stack, scan even
  pages in reverse and interleave automatically).
- Main preview canvas with zoom/pan, before/after split toggle, auto-deskew and
  crop-box handles, black/white point controls with live histogram and paper
  size / DPI readout.
- One-click **Scan**, **Import images** and **Export PDF**, plus theme parity
  with `fortphoto` (`FORTUI_THEME=fluent|classic`).
- **Gate:** Scripted `fortui` headless tests that import three pages, reorder
  them, apply auto-levels and export a PDF, verified via `pdfinfo` and
  `pdftoppm` page-order checks.

### Stage 4 — PDF page splicing and optional OCR

- Support replacing or appending scanned pages in an existing PDF (e.g.
  `fortscan splice base.pdf --replace 16=p16.png -o signed.pdf`) without
  re-encoding unchanged vector pages. Start with a clean `qpdf` bridge if
  needed, then replace with a pure-Fortran incremental PDF updater once needed.
- Optional invisible searchable OCR text layer generated via external
  `tesseract` CLI (`--ocr eng` or `--ocr eng+deu`) and written directly into the
  PDF content stream by `fortscan`'s PDF writer.
- **Gate:** Splice a cleaned scanned signature page onto the last page of a
  multi-page vector PDF and verify with `qpdf --check` and `pdftotext` that
  pages `1..N-1` keep their exact selectable text while page `N` shows the
  cleaned scan at matching A4 dimensions.

## Build and test conventions

- Standard `fpm.toml` manifest with `implicit-typing = false` and
  `implicit-external = false`, OpenMP enabled for image loops, built and tested
  with `fo` / `fpm`.
- Pure Fortran core with no C dependencies at build time, following the
  `lazy-fortran` workspace rules.
