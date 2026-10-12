# Data processing in lpjmlstats

This document sets out the design principles of the data layer of lpjmlstats: the data objects that hold
LPJmL output and the operations on them (aggregation, selection, arithmetic, units). Metrics are built
on this layer; their design is described in `design_doc_metrics.md`.

## At a glance

- **P1** `lpjmlstats` is built on top of `lpjmlkit` and uses its functionality wherever possible.
- **P2** Data and metadata stay consistent during all processing.
- **P3** Data has one fixed dimension order: space, time, bands.
- **P4** Every data object carries its physical unit, and all operations respect it.
- **P5** A region is a set of cells with fractional membership.

---

### P1 · Built on lpjmlkit

**`lpjmlstats` is built on top of `lpjmlkit` and uses the functionality of `lpjmlkit` wherever possible.
It adds only what statistical evaluation needs.**

Reading files, metadata, grids, selecting subsets, conversion to raster/terra formats and basic plotting come
from `lpjmlkit`. `lpjmlstats` adds arithmetic between outputs, aggregation over space and time, physical
units, derived bands (see e.g. the metric `TimeAvgMapTreeCover`) and regions. Its data objects are `lpjmlkit` data objects with these extensions, so everything that works on `lpjmlkit` data also works on them.

**Why.** One code base for reading and handling LPJmL data, and users can apply what they know from
`lpjmlkit` to benchmark results.

> **In the code**: `LPJmLDataCalc` inherits from `lpjmlkit::LPJmLData` and `LPJmLMetaDataCalc` from
> `lpjmlkit::LPJmLMetaData`. `read_io_calc()` and `subset()` wrap `lpjmlkit::read_io()` and
> the `lpjmlkit` `subset()` method; grids, cell areas and rasters use `LPJmLGridData`, `calc_cellarea()` and
> `as_terra()` from `lpjmlkit`. The terra format should always be preferred to the raster format.

### P2 · Data and metadata stay consistent

**Data and metadata need to stay consistent during all processing. Every operation that changes the
data also updates the metadata that describes it.**

The metadata describes the unit, the bands, the grid or regions the data refers to, and how the data has
been aggregated. When an operation changes any of these, it updates the metadata in the same step, so a data object is consistent with its metadata at any point of the processing. This is what lets presentation code (e.g. plot() functions) label results without further context (P9 of the metric design doc).

**Why.** Metadata that no longer matches the data leads to wrong labels, wrong units or wrong weights
without any error, and hides the processing history.

> **In the code**: the unit lives both in the `units` array and in the metadata and is synchronised by
> `copy_unit_array2meta()` / `copy_unit_meta2array()`. `add_band()` updates `nbands` and `band_names`.
> Aggregation records `space_aggregation` / `time_aggregation` and replaces the grid by the regions
> (`LPJmLRegionData`). `.check_internal_integrity()` checks bands and grid against the data. Not yet
> updated after aggregation: `ncell` (space) and `nyear`, `nstep` and the time format (time).

### P3 · One fixed dimension order: space, time, bands

**Contrary to `lpjmlkit`, which allows different dimension orders and formats, `lpjmlstats` assumes one
fixed dimension order: 1. space, 2. time, 3. bands.**

Space is given by cells, or by regions after aggregation over space; a longitude/latitude layout is not
supported. Time is a single dimension, also after aggregation (one step for the whole period, or one per
year). Differently ordered data are reordered to match this order when they become an
`lpjmlstats` data object.

**Why.** Aggregation, arithmetic and plotting can rely on the position of each dimension, which keeps
them simple and fast. The fixed dimension order also allows for faster vectorized operations,
provided that these run along the largest dimension (normally the cell dimension).

> **In the code**: the `LPJmLDataCalc` constructor reorders to `c("cell", "time", "band")` and stops for
> other space formats. `lpjmlkit::read_io()` reads in this order by default. After space aggregation the
> first dimension is named `region`.

### P4 · Units are part of the data

**Every data object carries its physical unit, and all operations respect it. Data without a unit is
marked as unitless.**

Arithmetic combines units: an area-weighted sum turns a density (per square metre) into a total, and a
relative difference is dimensionless. Units are converted only explicitly, e.g. into display units at
the end of a benchmark (P14 of the metric design doc).

**Why.** Unit errors are among the most common and least visible errors in model evaluation; carrying
the unit makes them impossible to miss.

> **In the code**: the data array is a `units` object. LPJmL units are defined in
> `inst/lpjml_units/udunits2.xml`. Chemical formula units such as `gCH4` are mapped to internal names
> (`safe_set_units()`), because udunits reads digits as exponents.


### P5 · A region is a set of cells with fractional membership

**A region assigns each grid cell the fraction of the cell that belongs to it. A cell can belong to
several regions in parts, and the fractions of a cell add up to at most one.**

Aggregation over space is then the same operation for every kind of region: the values of the cells,
multiplied by their fractions, are summed per region. After aggregation, the regions take the place of
the grid in the data object.

**Why.** Countries, the globe and any custom region set are handled by one mechanism, and cells on
borders are attributed correctly.

> **In the code**: `LPJmLRegionData` holds a grid and a sparse matrix (regions × cells) of fractions.
> Aggregation is `region_matrix %*% data`. `build_global_region()` and `read_cow_regions()` create the
> global and the country regions.

