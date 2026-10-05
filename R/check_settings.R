#' Check benchmark settings and data before running
#'
#' Checks whether a benchmark with the given directories, settings and
#' metric options can run through. Only metadata and grids are read, so the
#' check is fast. It is called at the start of \link{benchmark}.
#'
#' The following is checked:
#' - every entry of the settings is a metric class and all metric options
#'   exist and have a valid type,
#' - all directories exist, are distinct and contain LPJmL outputs together
#'   with a grid and a terr_area file,
#' - all outputs and selected bands exist and cover the years needed by
#'   the metrics,
#' - all outputs of a variable have the same structure (cells, time steps,
#'   bands and grid) in all directories; a different unit gives a warning,
#' - metric specific requirements, see the `check_input()` method of the
#'   metrics,
#' - the directory of the pdf report exists.
#'
#' @inheritParams benchmark
#' @param ... additional arguments as passed to \link{benchmark},
#' e.g. `output_file`.
#'
#' @return Invisibly `TRUE`. Stops with a list of all problems found.
#'
#' @examples
#' \dontrun{
#' check_settings("path_to_baseline_results", "path_to_under_test_results")
#' }
#' @export
check_settings <- function(baseline_dir, # nolint: cyclocomp_linter.
                           under_test_dirs,
                           settings = default_settings,
                           metric_options = NULL,
                           pdf_report = TRUE,
                           ...) {
  errors <- character(0)
  warns <- character(0)
  report <- function() {
    if (length(warns) > 0)
      warning(paste(c("check_settings():", paste("-", unique(warns))), collapse = "\n"),
              call. = FALSE)
    if (length(errors) > 0)
      stop(paste(c(paste0("Benchmark not started. ", length(unique(errors)), " problem(s) found:"),
                   paste("-", unique(errors))), collapse = "\n"), call. = FALSE)
  }

  # ---- settings and metric options ----
  if (!is.list(settings) || length(settings) == 0 || is.null(names(settings)) ||
        any(names(settings) == "") || anyDuplicated(names(settings)))
    errors <- c(errors, "settings must be a list with unique names for all entries")
  is_metric <- vapply(unlist(settings), function(x) inherits(x, "R6ClassGenerator"), logical(1))
  if (!all(is_metric))
    errors <- c(errors, "all entries of settings must be metric classes, e.g. c(GlobSumTimeAvgTable)")
  report() # the remaining checks need valid settings

  metrics <- initialize_metrics(settings)
  defaults <- lapply(metrics, function(m) m$m_options)
  errors <- c(errors, tryCatch({
    set_options(metrics, metric_options)
    NULL
  }, error = conditionMessage))
  for (m_name in intersect(names(metric_options), names(defaults))) {
    for (opt in intersect(names(metric_options[[m_name]]), names(defaults[[m_name]]))) {
      if (!option_type_ok(metric_options[[m_name]][[opt]], defaults[[m_name]][[opt]]))
        errors <- c(errors, paste0("option ", opt, " of ", m_name, " has the wrong type"))
    }
  }
  for (metric in metrics) {
    years <- suppressWarnings(as.numeric(metric$m_options$year_subset))
    if (length(years) == 0 || anyNA(years))
      errors <- c(errors, paste0("option year_subset of ", class(metric)[1],
                                 " must be a non-empty vector of years"))
  }
  report() # the remaining checks need valid options

  # ---- directories ----
  suffix <- getOption("lpjmlstats.file_extension", default = ".bin.json")
  dirs <- c(unlist(baseline_dir), unlist(under_test_dirs))
  if (length(unlist(baseline_dir)) != 1)
    errors <- c(errors, "baseline_dir must be a single directory")
  if (anyDuplicated(normalizePath(dirs, mustWork = FALSE)))
    errors <- c(errors, "a directory is given more than once")
  grids <- list()
  for (dir in dirs) {
    if (!dir.exists(dir)) {
      errors <- c(errors, paste0("directory does not exist: ", dir))
    } else if (length(list.files(dir, pattern = suffix)) == 0) {
      errors <- c(errors, paste0("no file with extension ", suffix, " found in directory ", dir,
                                 ". Please check if the path is correct and contains LPJmL output files."))
    } else {
      for (aux in c("grid", "terr_area")) {
        aux_file <- tryCatch(lpjmlkit::find_varfile(dir, aux), error = function(e) NULL)
        if (is.null(aux_file))
          errors <- c(errors, paste0("no ", aux, " file found in ", dir))
        else if (aux == "grid")
          grids[[dir]] <- lpjmlkit::read_io(aux_file, silent = TRUE)$data
      }
    }
  }
  base_dir <- unlist(baseline_dir)[1]
  valid_dirs <- dirs[dirs %in% names(grids)]
  for (dir in setdiff(valid_dirs, base_dir)) {
    if (!is.null(grids[[base_dir]]) && !isTRUE(all.equal(grids[[base_dir]], grids[[dir]])))
      errors <- c(errors, paste0("the grid in ", dir, " differs from the baseline grid"))
  }

  # ---- outputs of each variable ----
  for (var in names(settings)) {
    var_band <- split_variable_and_band(var)
    metrics_of_var <- metrics[vapply(settings[[var]], function(x) x$classname, character(1))]
    years <- range(years_needed(metrics_of_var))
    metas <- list()
    for (dir in valid_dirs) {
      file <- file.path(dir, paste0(var_band$var_pure, suffix))
      if (!file.exists(file)) {
        errors <- c(errors, paste0(var, ": file ", file, " does not exist"))
        next
      }
      meta <- tryCatch(lpjmlkit::read_meta(file), error = function(e) conditionMessage(e))
      if (is.character(meta)) {
        errors <- c(errors, paste0(var, ": cannot read ", file, " (", trimws(meta), ")"))
        next
      }
      metas[[dir]] <- meta$as_list()
      if (!is.null(meta$filename) && !file.exists(file.path(dir, meta$filename)))
        errors <- c(errors, paste0(var, ": data file ", meta$filename, " missing in ", dir))
      missing_bands <- setdiff(var_band$band, meta$band_names)
      if (length(missing_bands) > 0)
        errors <- c(errors, paste0(var, ": band(s) ", paste(missing_bands, collapse = ", "),
                                   " not found in ", file))
      if (years[1] < meta$firstyear || years[2] > meta$lastyear)
        errors <- c(errors, paste0(var, ": years ", years[1], "-", years[2], " are needed but ",
                                   file, " covers ", meta$firstyear, "-", meta$lastyear))
      for (metric in metrics_of_var) {
        problems <- metric$check_input(meta)
        if (length(problems) > 0)
          errors <- c(errors, paste0(var, ", ", class(metric)[1], ": ", problems, " (", dir, ")"))
      }
    }

    # P7: identical structure of the outputs of all setups
    base <- metas[[base_dir]]
    for (dir in setdiff(names(metas), base_dir)) {
      if (is.null(base)) break
      for (field in c("ncell", "firstcell", "nstep", "nbands", "band_names")) {
        if (!isTRUE(all.equal(base[[field]], metas[[dir]][[field]])))
          errors <- c(errors, paste0(var, ": ", field, " differs between the baseline (",
                                     toString(base[[field]]), ") and ", dir, " (",
                                     toString(metas[[dir]][[field]]), ")"))
      }
      if (!identical(base$unit, metas[[dir]]$unit))
        warns <- c(warns, paste0(var, ": unit differs between the baseline (", base$unit,
                                 ") and ", dir, " (", metas[[dir]]$unit, ")"))
    }
  }

  # ---- report ----
  output_file <- list(...)$output_file
  if (pdf_report && !is.null(output_file) && !dir.exists(dirname(output_file)))
    errors <- c(errors, paste0("directory of output_file does not exist: ", dirname(output_file)))

  report()
  invisible(TRUE)
}

# Check whether an option value can be used in place of its default.
# Numbers may also be given as strings (e.g. years or cells).
option_type_ok <- function(value, default) {
  if (is.null(default) || is.null(value))
    return(TRUE)
  if (is.logical(default))
    return(is.logical(value) && !anyNA(value))
  if (is.numeric(default))
    return(!anyNA(suppressWarnings(as.numeric(value))))
  TRUE
}
