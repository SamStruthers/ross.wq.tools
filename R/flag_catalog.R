#' @title List the QAQC flags available in the package
#' @export
#'
#' @description
#' Returns a reference table of every quality control flag in the package: the
#' key used to select it in [apply_qaqc_flags()], the flag text it adds, what it
#' does, the function that generates it, and what it needs to run.
#'
#' Flags with `in_apply_qaqc_flags = FALSE` are not run by [apply_qaqc_flags()].
#' DO noise and burial are being updated and will be added later; the suspect
#' flag and network check run after the orchestrator (see the *Applying QAQC
#' Flags* vignette).
#'
#' @returns A tibble with one row per flag and the columns `flag`, `flag_text`,
#' `description`, `generated_by`, `applies_to`, `site_parameters_needed`,
#' `external_inputs`, `options` and `in_apply_qaqc_flags`.
#'
#' @examples
#' flag_catalog()
#' @seealso [apply_qaqc_flags()]
#' @seealso [check_flag_requirements()]

flag_catalog <- function() {
  tibble::tribble(
    ~flag, ~flag_text, ~description, ~generated_by, ~applies_to, ~site_parameters_needed, ~external_inputs, ~options, ~in_apply_qaqc_flags,
    "field_notes", "sonde not employed; site visit; sv window",
    "Marks periods when the sonde was out of the water, each field visit, and a window from 15 minutes before to 60 minutes after each visit.",
    "add_field_flag()", "All parameters", "none", "field_notes", "none", TRUE,

    "missing", "missing data",
    "Marks timestamps where `mean` is NA.",
    "add_na_flag()", "All parameters", "none", "none", "none", TRUE,

    "repeat", "repeated value",
    "Flags a reading identical to the reading before or after it.",
    "add_repeat_flag()", "All parameters", "none", "none", "none", TRUE,

    "depth_shift", "sonde moved (in the `depth_change` column)",
    "Marks timestamps when the sonde was physically moved in its housing.",
    "add_depth_shift_flag()", "All parameters", "none",
    "field_notes (post2024 = TRUE) or level_shift_table (post2024 = FALSE)", "post2024: TRUE / FALSE", TRUE,

    "drift", "drift",
    "Flags periods with a steady upward linear trend (rolling 1-day and 3-day windows, reset at site visits), typical of biofouling.",
    "add_drift_flag()", "Turbidity, Chl-a Fluorescence", "Turbidity or Chl-a Fluorescence", "none", "none", TRUE,

    "spec", "outside of sensor specification range",
    "Flags values outside the manufacturer's specified range for the sensor.",
    "add_spec_flag()", "Parameters in the spec file", "none", "spec_table (package default provided)", "none", TRUE,

    "seasonal", "outside of seasonal range; slope violation",
    "Flags values outside the site's historical 1st-99th percentile for the season, and unusually steep changes between readings.",
    "add_seasonal_flag()", "Site-parameters in the threshold table", "none", "threshold_table", "none", TRUE,

    "intersensor check", "removes slope violation",
    "Not a flag. Removes slope violations that coincide with Temperature or Depth changes. Always run by apply_qaqc_flags().",
    "intersensor_check()", "All parameters at a site", "Temperature and Depth", "none", "none", TRUE,

    "frozen", "frozen",
    "Flags every parameter at a site when water temperature is at or below 0 C.",
    "add_frozen_flag()", "All parameters at a site", "Temperature", "none", "none", TRUE,

    "unsubmerged", "sonde unsubmerged",
    "Flags every parameter at a site when depth is at or below 0 and/or specific conductivity is at or below 10 uS/cm.",
    "add_unsubmerged_flag()", "All parameters at a site",
    "depth: Depth; sc: Specific Conductivity; depth_sc: both", "none", "method: depth / depth_sc / sc", TRUE,

    "malfunction", "reported sonde burial; reported sensor biofouling; reported depth calibration malfunction; reported sonde unsubmerged; reported sensor malfunction (in the `mal_flag` column)",
    "Flags periods that field staff reported as malfunctions.",
    "add_malfunction_flag()", "All parameters", "none", "malfunction_records", "none", TRUE,

    "do_noise", "DO interference; Possible burial",
    "DO only. Flags dips and low DO, and persistent interference as possible burial. Being updated; not yet in apply_qaqc_flags().",
    "find_do_noise()", "DO", "DO", "none", "none", FALSE,

    "burial", "Possible burial",
    "Copies the DO sensor's possible burial flag to every parameter at the site. Being updated; not yet in apply_qaqc_flags().",
    "add_burial_flag()", "All parameters at a site", "DO", "none", "none", FALSE,

    "suspect", "suspect data",
    "Flags unflagged points in mostly flagged or mostly missing 2-hour windows. Run after network_check().",
    "add_suspect_flag()", "All parameters", "none", "none", "none", FALSE,

    "network", "removes flags",
    "Removes flags that also occur at the upstream or downstream site. Run on the output of apply_qaqc_flags().",
    "network_check()", "All parameters", "Same parameter at neighbouring sites", "site order list", "none", FALSE
  )
}

# ---- Internal registry used by apply_qaqc_flags() --------------------------

# Selectable flags, in the order they are applied
.qaqc_flag_keys <- c("field_notes", "missing", "repeat", "depth_shift", "drift",
                     "spec", "seasonal", "frozen", "unsubmerged", "malfunction")

# Flags evaluated on a whole site rather than one site-parameter
.qaqc_site_flags <- c("frozen", "unsubmerged")

# Parameters add_drift_flag() works on
.qaqc_drift_parameters <- c("Turbidity", "Chl-a Fluorescence")

# Options per flag. `default = NULL` means the user must choose.
.qaqc_flag_options <- list(
  depth_shift = list(post2024 = list(choices = c("TRUE", "FALSE"), default = "TRUE")),
  unsubmerged = list(method = list(choices = c("depth", "depth_sc", "sc"), default = NULL))
)

# Parameters add_unsubmerged_flag() needs for each method
.qaqc_unsubmerged_needs <- list(
  depth = "Depth",
  sc = "Specific Conductivity",
  depth_sc = c("Depth", "Specific Conductivity")
)

# Columns required in each external input
.qaqc_required_columns <- list(
  field_notes = c("site", "DT_join", "sonde_employed", "sonde_moved", "last_site_visit",
                  "visit_comments", "sensor_malfunction", "cals_performed",
                  "turb_pre_clean", "turb_post_clean"),
  malfunction_records = c("site", "parameter", "start_DT", "end_DT", "notes"),
  spec_table = c("parameter", "min", "max"),
  threshold_table = c("site", "parameter", "season", "t_mean01", "t_mean99",
                      "t_slope_behind_01", "t_slope_behind_99"),
  level_shift_table = c("site", "DT_join", "type")
)

# Parse a flag string ("a,b,c" or "all") into ordered flag keys
.parse_flags <- function(flags) {
  if (!is.character(flags) || length(flags) == 0) {
    cli::cli_abort("{.arg flags} must be a string such as {.val field_notes,missing,repeat} or {.val all}.")
  }
  keys <- stringr::str_trim(unlist(stringr::str_split(flags, ",")))
  keys <- keys[keys != ""]
  if ("all" %in% keys) {
    return(.qaqc_flag_keys)
  }
  unknown <- setdiff(keys, .qaqc_flag_keys)
  if (length(unknown) > 0) {
    later <- intersect(unknown, c("do_noise", "burial"))
    msg <- c("Unknown flag{?s}: {.val {unknown}}.",
             "i" = "Available flags: {.val {(.qaqc_flag_keys)}}, or {.val all}.")
    if (length(later) > 0) {
      msg <- c(msg, "i" = "{.val {later}} {?is/are} being updated and not yet available in {.fn apply_qaqc_flags}.")
    }
    cli::cli_abort(msg)
  }
  .qaqc_flag_keys[.qaqc_flag_keys %in% keys]
}
