#' Default settings for the Benchmarking
#' @export

default_settings <- list(
  vegc  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  soilc = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  litc = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  vegn  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  soiln  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  soilnh4  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  soilno3  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  leaching  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  n_immo  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  n_mineralization  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  n_volatilization  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  n2_emis  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  n2o_denit  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  n2o_nit  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  nuptake  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  bnf  = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  firec = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  flux_estab = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  fpc = c(GlobSumTimeAvgTableFPC, GlobSumAnnTimeseriesFPC, TimeAvgMapWithAbsUndertest,
          TimeAvgMapTreeCover),
  gpp = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  npp = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  nbp = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  rh = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  evap = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  transp = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  interc = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  runoff = c(GlobSumTimeAvgTable, GlobSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  burntarea = c(GlobCellSumTimeAvgTable, GlobCellSumAnnAvgTimeseries, TimeAvgMapWithAbsUndertest),
  `pft_harvest.pft$rainfed temperate cereals;
  rainfed rice;
  rainfed maize;
  rainfed oil crops soybean;
  irrigated temperate cereals;
  irrigated rice;
  irrigated maize;
  irrigated oil crops soybean;
  rainfed grassland`  = c(GlobSumTimeAvgTablePFT_harvest,
                          GlobSumAnnTimeseriesPFT_harvest,
                          TimeAvgMapWithAbsUndertest)
)
