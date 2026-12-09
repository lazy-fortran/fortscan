# fortscan

Multi-page document scanner and PDF assembly tool in Fortran, built on
[FortUI](https://github.com/lazy-fortran/fortui),
[FortPix](https://github.com/lazy-fortran/fortpix),
[FortImg](https://github.com/lazy-fortran/fortimg) and
[FortZip](https://github.com/lazy-fortran/fortzip). No C imaging, PDF or
scanner library is linked.

```sh
fortscan discover                                   # eSCL scanners on the network
fortscan caps --scanner 192.168.1.20                # what a scanner offers
fortscan scan --scanner 192.168.1.20 --source adf -o contract.pdf
fortscan pack p1.jpg p2.png --mode bw --ocr eng+deu -o archive.pdf
fortscan splice contract.pdf --replace 16=signed.jpg -o signed.pdf
fortscan gui
```

| Area | What it does |
|---|---|
| Acquisition | eSCL (AirScan) over HTTP, or HTTPS through `curl`. Platen, simplex and duplex feeder, busy and warm-up retries, mDNS discovery, `scanimage` for SANE-only devices, manual duplex interleave |
| Cleanup per page | quarter turns, page-outline dewarp, background flattening, auto-deskew, black and white points that keep blue ink and red stamps, show-through knee, unsharp mask |
| Output | exact paper size (A4, A5, A3, Letter, Legal or W x H mm) at a chosen resolution. Colour or grey pages are JPEG, B&W pages are 1-bit Flate, plus lossless. Optional searchable text layer from `tesseract` |
| Splicing | replaces or appends pages of an existing PDF by an incremental update, so unchanged pages keep their bytes and text |
| GUI | page strip with thumbnails and drag reordering, before/after preview with zoom, histogram, page and document settings, scan, import, export |

Images without a stored resolution are fitted to the paper. Run
`fortscan --help` for all options. The design and its verification gates are
in [PLAN.md](PLAN.md).

```sh
fo test        # or: fpm test (needs qpdf, poppler-utils, ghostscript, tesseract-ocr)
```

MIT licence.
