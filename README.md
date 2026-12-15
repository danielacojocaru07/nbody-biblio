# Physics-Informed Graph-Based Surrogates for N-Body Dynamics — Reproducible Bibliometric Investigation

Supplementary repository and Quarto website accompanying:

> Cojocaru, D. (2026). *Physics-Informed Graph-Based Surrogates for N-Body Dynamics.* Faculty of Computer Science, West University of Timișoara (UVT).

## Overview

This repository contains the raw bibliographic exports, deterministic R data-preparation and bibliometric analysis scripts, processed datasets, generated figures/tables, and the Quarto website documenting the full methodology, PRISMA 2020 flow, and findings. All outputs are generated programmatically in R (`bibliometrix`, `dplyr`, `tidyr`, `ggplot2`, `jsonlite`) without manual GUI steps in Biblioshiny or VOSviewer.

## Repository Structure

```text
.
├── README.md
├── renv.lock                        # Pinned R package versions (R 4.6.2, bibliometrix 5.6.0)
├── .Rprofile                        # Activates renv automatically
├── .github/workflows/publish.yml    # GitHub Actions workflow to render & deploy Quarto site
├── data/
│   ├── raw/                         # Frozen database exports (Scopus, WoS, OpenAlex Q1/Q2/merged) & dataset_raw.csv
│   └── processed/                   # Deduplicated dataset_final.csv & bibliometrix object dataset_final.RData
├── scripts/
│   ├── 01_prepare_dataset.R         # Merge Q1+Q2, harmonize schemas, deduplicate (1,853 -> 970 records)
│   ├── 02_run_analysis.R            # Build bibliometrixDB object M and print summary statistics
│   └── 03_figures_tables.R          # Generate all figures, CSV tables, PRISMA/paper checks, and session_info.txt
└── site/                            # Quarto website source
    ├── _quarto.yml
    ├── index.qmd                    # Executive overview & corpus summary
    ├── scope.qmd                    # Research questions, boundaries & A/G/S search dimensions
    ├── methodology.qmd              # Exact database queries, iteration log, PRISMA 2020 flow & data quality
    ├── results.qmd                  # Main findings (Figures 2–11 & summary tables)
    ├── reproducibility.qmd          # Step-by-step script documentation & verification values
    ├── references.bib               # BibTeX references
    ├── styles.css
    ├── figures/                     # Generated PNG figures (300 dpi)
    └── tables/                      # Generated CSV tables & session_info.txt
