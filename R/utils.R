# Collection of small utility function applied across the package

# Warn when a deprecated argument is used and fall back to it if new arg is unset
deprecate_arg <- function(new_arg,
                          deprec_arg,
                          version = "1.0.0",
                          ignore_new_arg = FALSE) {
  new_name <- deparse(substitute(new_arg))
  deprec_name <- deparse(substitute(deprec_arg))
  if (!is.null(deprec_arg)) {
    if (is.null(new_arg) || ignore_new_arg) {
      new_arg <- deprec_arg
    } else {
      warning(
        "Argument `", deprec_name, "` will be ignored in favour of argument `",
        new_name, "`."
      )
    }
    message(
      "Argument `", deprec_name, "` is deprecated as of version ", version, ";",
      " use `", new_name, "` instead."
    )
  }
  new_arg
}

# Get the path of the output file of `var` in `dir`. LPJmL < 6.2.4 prefixed
# output file names with the time step (e.g. mgpp, aconv_loss_evap); fall back
# to such a file if its metadata identifies it as `var`, so that old runs remain
# usable with the default settings. Deprecated, remove the fallback in a later
# version.
find_output_file <- function(dir, var, suffix) {
  file <- file.path(dir, paste0(var, suffix))
  if (file.exists(file))
    return(file)
  for (prefix in c("m", "a")) {
    legacy_file <- file.path(dir, paste0(prefix, var, suffix))
    # check the name to not confuse e.g. mwater with water
    if (file.exists(legacy_file) &&
          identical(LPJmLMetaDataCalc$new(lpjmlkit::read_meta(legacy_file))$name, var)) {
      rlang::warn(
        paste0("Output file names with time step prefix (", basename(legacy_file),
               ") as written by LPJmL < 6.2.4 are deprecated",
               " and will not be supported in future versions of lpjmlstats."),
        .frequency = "regularly",
        .frequency_id = paste0("lpjmlstats_legacy_output_", dir)
      )
      return(legacy_file)
    }
  }
  file
}
