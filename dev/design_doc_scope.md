# Scope of lpjmlstats

This document sets out what lpjmlstats is for, what it leaves to other tools, and who uses it. The design
of its parts is described in `design_doc_metrics.md` and `design_doc_data_processing.md`.

## Purpose

lpjmlstats evaluates LPJmL results statistically. Its main task is benchmarking: assessing how LPJmL
outputs change when the LPJmL setup (code, settings, input data) is modified, by comparing one or more
setups under test with a baseline setup.

## In scope

- **Benchmarking:** `benchmark()` applies metrics to the outputs of a baseline and one or more setups
  under test, writes a PDF report, and returns the results for further analysis.
- **Metrics:** generic, configurable evaluations of outputs, and the building blocks for new ones
  (`design_doc_metrics.md`).
- **Data processing for evaluation:** aggregation over space and time, regions and
  unit-aware arithmetic on LPJmL output (`design_doc_data_processing.md`).
- **Checks before a run:** `check_settings()` reports flawed settings or data before a benchmark starts.

Smaller utilities are also included: `create_literature_pdf()` (a table of literature reference values)
and `bin2cdf()` (conversion of LPJmL binary output to NetCDF).

## Out of scope

| Task | Where it lives |
|---|---|
| Reading, writing and basic handling of LPJmL files, metadata and grids | `lpjmlkit` |
| Running LPJmL for the standard benchmark runs | LPJmL_internal (`benchmark/`) |
| Evaluation against observational data (ILAMB) | LPJmL_internal (`benchmark/ILAMB/`) |
| Judging whether an output is correct in absolute terms | Not a goal: metrics measure change relative to a baseline |

The ILAMB code still in lpjmlstats (`create_ilamb_report()`, `inst/ilamb/` and the `ilamb_report`
argument of `benchmark()`) is legacy. In October 2026 the team decided to run ILAMB from LPJmL_internal.

