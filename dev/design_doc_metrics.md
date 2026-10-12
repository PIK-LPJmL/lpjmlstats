# Metric design in lpjmlstats

This document sets out the design principles of metrics in lpjmlstats: what a metric is, how data flows
through it, and the rules a new metric has to follow.

## At a glance

**A · What a metric is**
- **P1** A metric measures how an output changes from a baseline setup to setups under test.
- **P2** A metric is a pipeline that stores its results; tables and figures are made from the stored results.
- **P3** Metrics are generic and can be applied to any output variable; configuration decides which metric evaluates which variable.

**B · How a metric processes data**
- **P4** Four stages (summarize, compare, plot, arrange), each with one job and a narrow view.
- **P5** The benchmark controls the metrics: it reads each file once and calls their stages.

**C · The variable group**
- **P6** Results are organized by variable, in variable groups.
- **P7** All members of a variable group have the same structure after every step.
- **P8** Every file is processed identically; the structure of a result never depends on data values.
- **P9** Data objects carry their own descriptions.
- **P10** The report shows exactly what a variable group contains.

**D · Building metrics**
- **P11** Metrics are built from small, general building blocks.
- **P12** A new metric inherits a pipeline and overrides only what differs.
- **P13** Options are declared with defaults, validated through tests, and belong to the metric.
- **P14** Units travel with the data; display units are applied once, at the end.
- **P15** Modification of LPJmLDataCalc objects needs to be done with care.

## Terms

| Term | Meaning | In the code |
|---|---|---|
| Variable | One LPJmL output file, optionally restricted to some of its bands | key of `settings`, e.g. `vegc` |
| Setup | One setup of an LPJmL run (including settings, code, input data etc.), identified by a short simulation identifier | `sim_ident` |
| Baseline / under test | The single reference setup / the setups evaluated against it | `baseline_dir` / `under_test_dirs` |
| Data object | An output or a reduced form of it, with its metadata (setup, role, aggregation), grid and unit | `LPJmLDataCalc` |
| Summary | The data object produced by reducing one file in the summarize stage | return value of `summarize()` |
| Compare item | One kind of comparison, holding one result per setup under test | e.g. `compare$diff2base` |
| Variable group | All summaries and comparison results of one variable within one metric; these are its members | `VarGrp`, `var_grp` |
| Structure | The dimensions of a data object (cells or regions, time, bands) with their sizes and labels; not its values, not its unit | `dim()`, `dimnames()` |
| Option | A named setting of a metric with a default | `m_options` |

## Overview

How data flows through one metric, for one variable:

```text
1 read          each setup's file once, with all years any metric of the variable needs;
                tagged with setup and role, and used by every metric of the variable

   baseline vegc            under test 1 vegc          under test 2 vegc
         │                          │                          │
         ▼                          ▼                          ▼
2 summarize     the same for every file: the metric's year and cell subset, then its
  (each file)   reduction, e.g. global sum → time mean; the raw data is then released
         │                          │                          │
         ▼                          ▼                          ▼
   ┌─ variable group vegc ────────────────────────────────────────────┐
   │ baseline                 under test 1               under test 2 │
   └────────────────────────────────┬─────────────────────────────────┘
                                    ▼
3 compare       once all summaries exist: adds compare items (here diff2base and diff_%)
  (each group)  with one result per setup under test, and may remove members (P10)
                                    ▼
   ┌─ variable group vegc ────────────────────────────────────────────┐
   │ baseline                 under test 1               under test 2 │
   │                           diff2base 1                diff2base 2 │
   │                            diff_% 1                   diff_% 2   │
   └────────────────────────────────┬─────────────────────────────────┘
                                    ▼
4 units         every member converted to display units, e.g. gC → GtC
                                    ▼
5 plot          all variable groups of the metric → a table, or one figure per member
  (each metric) and band; runs at report time and can be repeated (P2)
                                    ▼
6 arrange       title, description and layout → the metric's report section
```

How results are organized:

```text
benchmark result                              list of metrics (+ simulation table, author, description)
├── GlobSumTimeAvgTable                       metric
│   ├── options                               e.g. year_subset, font_size
│   └── variable groups                       one per variable the metric evaluates
│       ├── vegc                              variable group: all data objects below share one structure (P7)
│       │   ├── baseline      ─▶ data object  one summary
│       │   ├── under test                    one summary per setup under test
│       │   │   ├── 5.9.5     ─▶ data object
│       │   │   └── 6.0.0     ─▶ data object
│       │   └── comparisons                   one entry per compare item …
│       │       ├── diff2base                 … each with one result per setup under test
│       │       │   ├── 5.9.5 ─▶ data object
│       │       │   └── 6.0.0 ─▶ data object
│       │       └── diff_%
│       │           ├── 5.9.5 ─▶ data object
│       │           └── 6.0.0 ─▶ data object
│       └── soilc …                           same layout
├── GlobSumAnnAvgTimeseries …                 same layout; no comparisons
└── TimeAvgMapWithAbsUndertest …              same layout; baseline removed by compare (P10)

data object = array (cells or regions × time × bands) + unit + metadata (setup, role, aggregation)
```

---

## Part A · What a metric is

### P1 · A metric measures change from a baseline

**A metric is a standard way to assess how one model output changes in one or more setups under test compared to a baseline setup.**

The baseline is the fixed reference. Every comparison is between one setup under test and the
baseline, never between two setups under test. A metric does not judge whether an output is correct.
It makes the effect of a change in model code or configuration visible and measurable.

**Why.** One fixed reference keeps the results of all metrics and variables consistent with each other.

> **In the code**: every built-in comparison is computed from `x - var_grp$baseline` for each
> under-test summary `x`.

### P2 · A metric is a pipeline and a store of its results

**A metric defines how raw output becomes report content, and it keeps every result it computes.
Tables and figures are always made from these stored results.**

The numbers are computed once, during the benchmark. Presentation can be repeated at any time without
recomputing anything: with other options, as single figures, or outside the report.

**Why.** Adjusting a figure stays cheap, and every reported number can be traced back to stored data.

> **In the code**: the benchmark result is a list of metric objects. `bm$<metric>$plot()` re-creates
> the figures. After changing `bm$<metric>$m_options`, `create_pdf_report(bm)` re-renders the report
> without recomputation.

### P3 · Metrics are generic and can be applied to any output variable; configuration connects them to variables

**A metric never refers to a particular output variable. Configuration, not code, decides which
metrics evaluate which variable, and with which options.**

The same metric evaluates any variable for which its processing makes sense: a global sum for carbon
pools, a global average for temperatures. Evaluating a new variable, or an existing one differently, is
a configuration change. New code is needed only when no existing metric expresses the evaluation.

**Why.** The evaluations are flexible and keep changing. An existing metric must be easy to choose and a new metric easy to build.

> **In the code**
> ```r
> settings <- list(vegc       = c(GlobSumTimeAvgTable, TimeAvgMap),
>                  msoiltemp1 = c(GlobAvgTimeAvgTable, TimeAvgMap))  # temperature: average, not sum
> metric_options <- list(TimeAvgMap = list(highlight = "soiltemp1"))
> ```

---

## Part B · How a metric processes data

### P4 · Four stages, each with one job and a narrow view

**Every metric has the same four stages, which always run in the same order. Each stage has one job
and sees only the data that job needs.**

1. **Summarize** reduces one raw file to a summary, usually by reducing its space, time and/or band
   dimensions. It sees a single file and knows nothing about the other setups.
2. **Compare** computes measures of change between the baseline summary and each under-test summary.
   It sees one variable group and is the only stage in which setups meet. It also decides which
   results stay visible (P10).
3. **Plot** turns the stored results of all variables into figures or a table. It produces no new
   results.
4. **Arrange** lays out the figures in the metric's report section, under the metric's title and
   description. Each metric corresponds to one section in the report, and this stage lays out
   the plots of this section.

**Why.** Narrow views keep stages simple, testable and individually replaceable (P12). They also make
identical processing of all files possible (P8).

> **In the code**: the stages are methods of the R6 class `Metric` (`R/MetricVarGrp.R`):
> - `summarize(data)` returns a new summary.
> - `compare(var_grp)` edits the variable group in place; its return value is ignored.
> - `plot()` reads `self$var_grp_list`.
> - `arrange_plots(plotlist)` prints into the report.
>
> `GlobSumTimeAvgTable` (`R/Metric_subclasses.R`) is a short, complete example.

### P5 · The benchmark controls the metrics

**A metric only declares what its stages do. The benchmark decides when stages run, how files are
read and what is cached.**

The benchmark processes one variable at a time. It reads each setup's file once, covering all years
the variable's metrics need. It then lets every metric take its summary and releases the raw data.
Comparisons follow once all summaries exist, then unit conversion (P14), then the report. Identical
computations on identical data are cached.

This places three constraints on a stage:
- It must not depend on the processing order.
- It must keep no state outside its variable groups.
- It cannot return to the raw data later.

**Why.** Raw outputs are large; reading each file once keeps memory use bounded and metrics independent.

> **In the code**: `benchmark()` calls `retrieve_summaries()`, which calls each metric's
> `capture_summary()`. This is followed by `compare_summaries()` and `apply_unit_conversion_table()`
> (`R/benchmark.R`). `aggregate()` and `read_file()` are memoised on data content
> (`R/memoise_functions.R`).

---

## Part C · The variable group

### P6 · Results are organized by variable, in variable groups

**Within a metric, all results for one variable form a variable group. It holds the baseline summary,
one summary per setup under test, and the comparison results, grouped by compare item and then by
setup.**

Compare works on one variable group, and plot iterates over all of them. Results are addressed by
simulation identifier, so any number of setups can be benchmarked at once.

**Why.** Grouping by metric first matches the report, which has one section per metric. Grouping by
variable gives compare exactly the data it needs.

> **In the code**
> ```r
> bm$<metric>$var_grp_list$<variable>$baseline
> bm$<metric>$var_grp_list$<variable>$under_test$<sim_ident>
> bm$<metric>$var_grp_list$<variable>$compare$<compare_item>$<sim_ident>
> ```

### P7 · All members of a variable group have the same structure after every step

*This is the central invariant of the metric design.*

**After every processing step, all data objects in a variable group have identical structure: the
same cells or regions, time steps and bands, with the same labels. This covers the baseline summary,
the under-test summaries and the comparison results. It requires the raw files of all setups to be
identically structured, and every step to preserve that.**

Three things rely on it:
1. **Comparisons work element by element.** A difference is meaningful only if each element refers to
   the same place, time and band in both operands.
2. **Presentation treats a variable group as one aligned stack.** It reads the layout (bands, regions,
   variable, unit) from any single member, then cuts every member the same way. Tables match members
   row by row on band names.
3. **Members share colour scales and axis ranges.** That only makes sense for the same quantity on the
   same support.

`check_settings()` checks the input files before a benchmark starts (cells, time steps, bands and
grid of all setups, years needed, metric specific requirements). The processing steps themselves are
not checked, and arithmetic is lenient, so some violations in a metric would pass silently:
- Arithmetic stretches size-one dimensions to fit the other operand.
- An under-test result with fewer bands than the baseline is accepted.
- Aggregation can make different inputs look alike: setups covering different years both become one
  "simulation period" value.

Comparison results are members too. A compare stage may produce results with a different structure,
e.g. one band combining all bands. It must then remove the summaries from the variable group (P10).
Units are not part of the structure: a relative difference is dimensionless.

**Why.** It makes comparisons meaningful and lets all presentation code be generic.

> **In the code**: `VarGrp$apply_to_any_lpjml_calc()` reads the layout from the first member it finds
> (e.g. `get_band_names()`). `create_map_plots()` then subsets every member with
> `transform_lpjml_calcs()`. The arithmetic in `.__apply_operator__()` (`R/LPJmLDataCalc.R`) checks only
> dimensions longer than one, and fits the second operand's bands to those of the first.

### P8 · Every file is processed identically

**All files of a variable go through the same steps with the same options. The structure of each
result depends only on the input structure and the options, never on data values.**

This is how P7 is kept: identical input structure plus identical, value-independent steps give
identical structure after every step. As a consequence, options belong to the metric, not to a setup
(P13). For example:
- **Fine:** selecting bands by name, or marking values as missing.
- **Not fine:** dropping cells where a value is zero, because the dropped cells differ between setups.

**Why.** A difference between setups must come from the model, never from the processing.

> **In the code**: `capture_summary()` (`R/MetricVarGrp.R`) applies the metric's `year_subset` and
> `cell_subset` identically to every file before calling `summarize()`.

### P9 · Data objects carry their own descriptions

**Every data object carries what is needed to present it on its own:**
- **its setup;**
- **its role in the variable group (baseline, under test, or compare item);**
- **its aggregation state;**
- **its variable name, bands and unit.**

Presentation code can therefore draw any member without context:
- Table columns are labelled by role and setup.
- Map titles are built from variable, band, setup, compare item and unit.
- Colour scales are chosen by role.
- In time series, line type follows role and colour follows setup.

**Why.** One generic presentation function serves all metrics of a family and any number of setups.

> **In the code**: `LPJmLMetaDataCalc` (`R/LPJmLMetaDataCalc.R`) adds `sim_ident`, `pos_in_var_grp`,
> `space_aggregation` and `time_aggregation`. The benchmark sets `sim_ident` and `pos_in_var_grp` when
> it reads a file, and `add_compare_meta()` sets them after compare. The `lpjml_calc_to_*()` renderers
> read them.

### P10 · The report shows exactly what a variable group contains

**Nothing separate specifies what to display. Every member still in a variable group after the compare
stage is presented. A member that should not appear is removed by the compare stage.**

The map metrics differ only in which members their compare stage keeps:
- differences only;
- absolute values and differences;
- under-test values and differences.

A metric without a compare stage presents its summaries alone, e.g. the time series of all setups.
Removed members are also gone from the stored results.

**Why.** One mechanism controls the content and presentation stays generic. Removing members also
restores identical structure when comparison results are shaped differently (P7).

> **In the code**
> ```r
> # TimeAvgMap: differences only
> var_grp$compare <- list(diff2base = lapply(var_grp$under_test, function(x) x - var_grp$baseline))
> var_grp$baseline <- NULL; var_grp$under_test <- NULL
> ```

---

## Part D · Building metrics

### P11 · Metrics are built from small, general building blocks

**A metric is assembled from a small set of general building blocks. Metrics differ in how they combine
the blocks, not in low-level code.**

The data blocks are:
- aggregation in space, to the globe, countries or custom regions, as a sum, mean, area-weighted sum or
  area-weighted mean;
- aggregation in time, to the whole period or to years, as a mean;
- selection of cells, time steps or bands;
- unit-aware arithmetic;
- derivation of a new band from existing bands.

The presentation blocks are the table, time-series and map renderers, each with its layout.

Metric names use this vocabulary: space aggregation, then time aggregation, then presentation, then a
qualifier. The name does not encode the order in which the blocks are applied.

**Why.** Simple blocks make metrics easy to build and read, and a block tested once is correct in every
metric that uses it.

> **In the code**: the data blocks are `aggregate(x, cell = list(to, stat), time = list(to, stat))`,
> `subset()`, `+ - * /` and `x$add_band()`. The presentation blocks are `create_*_plots()` with
> `arrange_*()`. Method forms such as `x$add_band()` modify `x` itself (P15).

### P12 · A new metric inherits a pipeline and overrides only what differs

**A new metric starts from the existing metric whose stages it can reuse, and replaces only the stages
that differ. To extend a stage, it runs the original stage and builds on the result.**

The top-level metrics define the presentation families: tables, time series and maps. These are the
three established standards of LPJmL benchmarking. Each family fixes the compare, plot and arrange
stages. Specialised metrics mostly change only summarize (with title and description) or only compare.
Inheritance therefore means "reuses the pipeline of", not "is a scientific special case of".

**Why.** Each metric stays small, and improvements to a family reach all its members.

> **In the code**: R6 classes in `R/Metric_subclasses.R`, rooted in `GlobSumTimeAvgTable`,
> `GlobSumTimeseries` and `TimeAvgMap`. A typical extension:
> ```r
> compare = function(var_grp) {      # TimeAvgMapWithAbsUndertest: run parent, then adjust
>   super$compare(var_grp)
>   var_grp$baseline <- NULL
> }
> ```
> `super$` reaches only methods, so inherited fields such as `description` are extended in
> `initialize()`.

### P13 · Options are declared with defaults, validated through tests, and belong to the metric

**Every configurable aspect of a metric is a named option with a default, declared by the metric. The
declared options are the complete set it accepts; anything else is rejected. An option applies to
everything the metric processes: all its variables and all setups.**

Every metric has an option for the years it considers, and optionally a cell subset. Each metric exists
once per benchmark, so a variable that needs different options needs a different metric. A new metric that
changes the default of one option of its parent must restate the full option list, because declared options replace
the inherited ones.

**Why.** Defaults make metrics usable without configuration, and validation catches misspelled options
before a long run.

> **In the code**: options are the R6 field `m_options`. `set_options()` stops on
> names that are not declared. `initialize_metrics()` creates one object per metric class.

### P14 · Units travel with the data; display units are applied once, at the end

**Every data object carries its physical unit through every step, and arithmetic keeps units
consistent. Conversion to display units happens once, after all comparisons, in the same way for every
member.**

Area weighting turns densities into totals, relative differences become dimensionless, and the unit
always matches the numbers. One conversion table defines the display units (e.g. gC to GtC).

**Why.** Display units change in one place, and all members of a variable group are shown in the same
units.

> **In the code**: the data is a `units` array inside `LPJmLDataCalc`. `apply_unit_conversion_table()`
> runs after `compare_summaries()`, using `inst/unit_conversions.csv`.

### P15 · Modification of LPJmLDataCalc objects needs to be done with care

**Data objects are not copied when they are passed on or stored. Several places can hold the very same
object, and a change made through one is visible through all of them. So a stage treats every object it
receives as read-only, creates new objects for its results, and stores only objects that are stored
nowhere else. Modifying an object the stage created itself is fine.**

Sharing is easy to miss in two ways:
- Identical computations are cached, so two metrics can receive the same result object.
- A compare stage that stores the baseline summary itself as a comparison result makes one object appear
  in two roles. Labelling it in one role then relabels it in the other.

Presentation always works on copies.

**Why.** Accidental sharing has silent effects that surface far from their cause.

> **In the code**: operators and `aggregate()` return deep copies (`o1$clone(deep = TRUE)`), and plot
> functions use `var_grp$deep_clone()`. The test metric `.DoNothing` (`tests/testthat/helper.R`) shows
> the anti-pattern: `list(nodiff = list(sim1 = var_grp$baseline))`.

---

## Checklist for a new metric

1. **Configuration first.** An existing metric with other options may already do the job (P3, P13).
2. **Inherit** from the metric whose presentation you want. Override only the stages that differ, and
   extend them rather than copying (P12).
3. **Summarize:**
   - combine building blocks (P11);
   - apply the same value-independent steps to every file (P8);
   - do not modify the input (P15).
4. **Compare:**
   - compare against the baseline (P1);
   - create new objects (P15);
   - keep the remaining members structurally identical, removing the summaries if needed (P7);
   - remember that what you keep is what is shown (P10).
5. **Describe and configure.** Write the title and description. Declare every configurable aspect as an
   option with a default, and restate the full list when changing one (P4, P13).
6. **Test** with a multi-band output and at least two setups under test, and render the report once.
