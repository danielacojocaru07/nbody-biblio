# Physics-Informed Graph-Based Surrogates for N-Body Dynamics — Reproducible Bibliometric Investigation

Reproducible bibliometric investigation and Quarto website documenting the literature on **physics-informed and structure-aware neural models of dynamical systems**, with gravitational *N*-body dynamics as the primary application context:

> Cojocaru, D. (2026). *Physics-Informed Graph-Based Surrogates for N-Body Dynamics.* Faculty of Informatics, West University of Timișoara (UVT).

Live repository: [github.com/danielacojocaru07/nbody-biblio](https://github.com/danielacojocaru07/nbody-biblio)

## Overview

This repository contains the raw bibliographic exports, deterministic R data-preparation and bibliometric analysis scripts, processed datasets, generated figures and tables, and the Quarto website documenting the full methodology, PRISMA 2020 flow, and findings (2015–2024). All outputs are generated programmatically in R (`bibliometrix`, `dplyr`, `tidyr`, `ggplot2`, `jsonlite`, `maps`) without manual GUI steps in Biblioshiny or VOSviewer.

## Repository Structure

```text
.
├── README.md
├── .gitignore
├── data/
│   ├── raw/                         # Frozen database exports (Scopus, WoS, OpenAlex Q1/Q2/merged) & dataset_raw.csv
│   ├── processed/                   # De-duplicated dataset_final.csv & bibliometrix object dataset_final.RData
│   └── curated/                     # OpenRefine output (TSV) & WoS plain-text file
├── run_all.R                        # Runs scripts 01-05
├── docs/                            # Rendered Quarto website output (GitHub Pages root)
├── scripts/
│   ├── 01_prepare_dataset.R         # Merge Q1+Q2, harmonise schemas, de-duplicate (1,853 -> 970 records)
│   ├── operations.json              # OpenRefine curation history
│   ├── 02_openrefine_apply.R        # Apply the history (needs a running OpenRefine)
│   ├── 03_convert_to_wos.R          # Curated CSV/TSV (or Scopus/WoS export) -> WoS plain text
│   ├── 04_build.R                   # Import with convert2df (969 documents)
│   └── 05_analysis.R                # Figures, tables, session_info.txt
└── site/                            # Quarto website source
    ├── _quarto.yml
    ├── index.qmd                    # Home: overview, research questions & corpus summary
    ├── methodology.qmd              # Exact database queries, iteration log, PRISMA 2020 flow & data quality
    ├── results.qmd                  # Main findings (Figures 1–12 & summary tables)
    ├── reproducibility.qmd          # Environment, step-by-step script documentation & expected values
    ├── figures/                     # Generated PNG figures
    └── tables/                      # Generated CSV tables & session_info.txt
```

## Quick Start

Start OpenRefine (3.9.3, default port 3333), then from the repository root:

```bash
Rscript run_all.R
quarto render site
```

Needs R with `bibliometrix`, `dplyr`, `tidyr`, `ggplot2`, `jsonlite`, `maps`, `httr2`.

* **Inputs:** `data/raw/` (`Scopus_Q1.csv`, `Scopus_Q2.csv`, `WoS_Q1.txt`, `WoS_Q2.txt`, `OpenAlex_Q1.json`, `OpenAlex_Q2.json`)
* **Processed data:** `data/processed/dataset_final.csv` and `data/processed/dataset_final.RData`
* **Site assets & build:** `site/figures/`, `site/tables/`, and rendered HTML in `docs/`