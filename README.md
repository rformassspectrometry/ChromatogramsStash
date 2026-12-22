# ChromatogramsStash

*A safe way to store your `Chromatograms` objects in interoperable formats.*

[![Project Status: WIP – Initial development is in progress, but there has not yet been a stable, usable release suitable for the public.](https://www.repostatus.org/badges/latest/wip.svg)](https://www.repostatus.org/#wip)
[![Test-R-universe](https://github.com/RforMassSpectrometry/ChromatogramsStash/workflows/Test-R-universe/badge.svg)](https://github.com/RforMassSpectrometry/ChromatogramsStash/actions?query=workflow%3ATest-R-universe)
[![codecov](https://codecov.io/gh/rformassspectrometry/ChromatogramsStash/graph/badge.svg?token=dOEe7No0HB)](https://codecov.io/gh/rformassspectrometry/ChromatogramsStash)
[![:name status badge](https://rformassspectrometry.r-universe.dev/badges/:name)](https://rformassspectrometry.r-universe.dev/)
[![years in bioc](http://bioconductor.org/shields/years-in-bioc/ChromatogramsStash.svg)](https://bioconductor.org/packages/ChromatogramsStash)
[![license](https://img.shields.io/badge/license-GPL--3.0-brightgreen.svg)](https://opensource.org/license/gpl-3.0)

---

## Overview

[**MsStash**](https://github.com/RforMassSpectrometry/MsStash) defines a
framework for flexible, language-agnostic import and export formats for
chromatograms data objects in R. The **ChromatogramsStash** package
implements this framework for `Chromatograms` objects and its data backends.

---

## Key Features

- 📦 Export/import `Chromatograms` objects and related `MsBackend`
   implementations across interoperable file formats
- 🧩 Modular design via S4 **parameter classes** and generic methods
- 🔄 Fully integrated with [Bioconductor](https://bioconductor.org)'s
  **alabaster.base** package.

---

## Supported Formats

### ✅ Plain Text (`PlainTextParam`)
- Tab-delimited export/import for key objects.

### ✅ Alabaster (`AlabasterParam`)
- Structured archival using HDF5 and JSON (via
  [`alabaster.base`](https://doi.org/doi:10.18129/B9.bioc.alabaster.base))

## Supported Chromatograms data objects

From the [*Chromatograms*](https://bioconductor.org/packages/Chromatograms) package:

- `Chromatograms`
- `ChromBackendMzR`
- `ChromBackendMemory`
- `ChromBackendSpectra`

---

## 🤝 Contributing

We appreciate contributions of all kinds — from bug fixes and tests to
documentation and new format support.

If you're planning to contribute:

1. Read our [contribution guidelines](https://rformassspectrometry.github.io/RforMassSpectrometry/articles/RforMassSpectrometry.html#contributions)
2. Follow the [RforMassSpectrometry style guide](https://rformassspectrometry.github.io/RforMassSpectrometry/articles/RforMassSpectrometry.html)
3. Fork the repo, create a branch, implement your changes, and submit a pull
   request
4. For new formats, implement:
   - A `*Param` S4 class
   - A `readMsObject()` and/or `saveMsObject()` method
   - Tests in `tests/testthat/`
---

### 📜 Code of Conduct

We follow the [**RforMassSpectrometry Code of
Conduct**](https://rformassspectrometry.github.io/RforMassSpectrometry/articles/RforMassSpectrometry.html#code-of-conduct)
to maintain an inclusive and respectful community.

## 📄 License

The *ChromatogramsStash* code is provided under a
[GPL-3](https://opensource.org/license/gpl-3.0) license. The documentation,
including the manual pages and the vignettes, are distributed under a [CC
BY-SA](https://creativecommons.org/licenses/by-sa/4.0/) license.

---

# Funding information

Part of this work was funded by the **Autonomous Province of
Bolzano** under the **MetaRbolomics4Galaxy** project (CUP: D53C25001030003) from
the *Joint Projects South Tyrol–Germany 2025* funding program and by the DFG
grant
no. [564004112](https://gepris.dfg.de/gepris/projekt/564004112?language=en).


![funding](https://github.com/rformassspectrometry/MsBackendMassIVE/raw/main/man/figures/SuedDFG-60.png)
