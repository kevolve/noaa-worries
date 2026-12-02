# Reef SST projections (S2P3-R v2.0 downscaled CMIP6; McWhorter et al. 2022).
#
# Stored on the model's 0.1 degree grid by
# A_scripts/functions/convert_projections.py:
#   <projection root>/grid/cells.csv        cell_id, lon, lat, n_reefs, ...
#   <projection root>/grid/reef_cells.csv   reef_uid -> cell_id
#   <projection root>/grid/cell_noaa.csv    cell_id -> the 4 NOAA cell_ids it covers
#   <projection root>/grid/data/model=<model>/scenario=ssp<xxx>/sst.parquet
#       cell_id, date, sst_x100 (SST x 100)
# Grid: cell_id = iy * 151 + ix; lon = 142.0 + 0.1 * ix; lat = -30.0 + 0.1 * iy.
# cell_id < 0 marks a series whose reefs have no coordinates.

utils::globalVariables(c("reef_uid", "model", "scenario", "sst", "year", "cell_id",
                         "n_days", "value", "metric", "unique_id"))

#' Locate the projections folder
#'
#' Lookup order: `options(crw.projection_root = )`, the `CRW_PROJ_ROOT`
#' environment variable, then the first existing directory under
#' `projection_roots` in the configuration.
#'
#' @return Path to the folder holding the projection CSVs and `grid/`.
crw_projection_root <- function() {
  root <- getOption("crw.projection_root", Sys.getenv("CRW_PROJ_ROOT", unset = ""))
  if (nzchar(root)) return(root)
  roots <- unlist(crw_config()$projection_roots)
  hit <- roots[dir.exists(roots)]
  if (!length(hit)) {
    stop("No projections folder found. Set options(crw.projection_root = ) or ",
         "CRW_PROJ_ROOT, or edit 'projection_roots' in crw_config.json.")
  }
  unname(hit[1])
}

crw_projection_grid_dir <- function(root = crw_projection_root()) {
  dir <- file.path(root, "grid")
  if (!file.exists(file.path(dir, "reef_cells.csv"))) {
    stop("No gridded projections at ", dir, ". Run, from the repository root:\n",
         "  python3 A_scripts/functions/convert_projections.py grid\n",
         "  python3 A_scripts/functions/convert_projections.py convert")
  }
  dir
}

#' Projection grid cells
#'
#' @inheritParams crw_open_projections
#' @return A tibble with `cell_id`, cell-centre `lon` and `lat`, `n_reefs`,
#'   and the share of the cell's reefs for which it is the nearest occupied
#'   cell (`share_nearest`) or the cell containing them (`share_inside`).
crw_projection_cells <- function(root = crw_projection_root()) {
  utils::read.csv(file.path(crw_projection_grid_dir(root), "cells.csv")) %>%
    tibble::as_tibble()
}

#' Reef to projection cell lookup
#' @inheritParams crw_open_projections
#' @return A tibble with `reef_uid` (character) and `cell_id`.
crw_projection_reef_cells <- function(root = crw_projection_root()) {
  utils::read.csv(file.path(crw_projection_grid_dir(root), "reef_cells.csv"),
                  colClasses = c(reef_uid = "character")) %>%
    tibble::as_tibble()
}

#' Projection cell to NOAA CoralTemp cell lookup (4 NOAA cells per cell)
#' @inheritParams crw_open_projections
#' @return A tibble with `cell_id` and `noaa_cell_id`.
crw_projection_cell_noaa <- function(root = crw_projection_root()) {
  utils::read.csv(file.path(crw_projection_grid_dir(root), "cell_noaa.csv")) %>%
    tibble::as_tibble()
}

#' Open the gridded projections as an Arrow dataset
#'
#' `model` and `scenario` (e.g. "ssp245") come from the folder names.
#'
#' @param root Projections folder.
#' @return An `arrow::Dataset` with `cell_id`, `date`, `sst_x100`, `model`,
#'   `scenario`.
crw_open_projections <- function(root = crw_projection_root()) {
  arrow::open_dataset(file.path(crw_projection_grid_dir(root), "data"),
                      format = "parquet", partitioning = arrow::hive_partition())
}

#' Daily projected SST for grid cells
#'
#' @param cells Projection `cell_id`s.
#' @param models,scenarios Optional subsets, e.g. `scenarios = c("ssp245", "ssp585")`.
#' @inheritParams crw_open_projections
#' @return A tibble with `cell_id`, `model`, `scenario`, `date` and `sst`.
crw_read_projection_cells <- function(cells, models = NULL, scenarios = NULL,
                                      root = crw_projection_root()) {
  ids <- as.integer(cells)
  ds <- crw_open_projections(root) %>% dplyr::filter(cell_id %in% ids)
  if (!is.null(models)) {
    keep_models <- models
    ds <- ds %>% dplyr::filter(model %in% keep_models)
  }
  if (!is.null(scenarios)) {
    keep_scenarios <- scenarios
    ds <- ds %>% dplyr::filter(scenario %in% keep_scenarios)
  }
  ds %>%
    dplyr::collect() %>%
    crw_scale() %>%
    dplyr::select(cell_id, model, scenario, date, sst) %>%
    dplyr::arrange(cell_id, model, scenario, date)
}

#' Daily projected SST for one or more reefs
#'
#' Each reef is looked up in the reef-to-cell table and given its cell's series.
#'
#' @param uid GBR reef UNIQUE_ID(s), as character or numeric.
#' @inheritParams crw_read_projection_cells
#' @return A tibble with `reef_uid`, `cell_id`, `model`, `scenario`, `date`
#'   and `sst`.
crw_read_projection <- function(uid, models = NULL, scenarios = NULL,
                                root = crw_projection_root()) {
  ids <- format(uid, scientific = FALSE, trim = TRUE)
  lookup <- crw_projection_reef_cells(root) %>% dplyr::filter(reef_uid %in% ids)
  if (!nrow(lookup)) return(tibble::tibble(reef_uid = character(), cell_id = integer(),
                                           model = character(), scenario = character(),
                                           date = as.Date(character()), sst = numeric()))
  crw_read_projection_cells(unique(lookup$cell_id), models, scenarios, root) %>%
    dplyr::inner_join(lookup, by = "cell_id", relationship = "many-to-many") %>%
    dplyr::select(reef_uid, cell_id, model, scenario, date, sst) %>%
    dplyr::arrange(reef_uid, model, scenario, date)
}

#' Reef lookup table
#'
#' @param path CSV with `reef_index`, `reef_id`, `unique_id`, `gbr_name`,
#'   `lon`, `lat` and `cell_id` (NOAA cell).
#' @return A tibble; `unique_id` is character to match `reef_uid`.
crw_reefs <- function(path = file.path("C_gbr", "gbr_reefs.csv")) {
  utils::read.csv(path, colClasses = c(unique_id = "character")) %>%
    tibble::as_tibble()
}

#' Annual mean and maximum of a daily SST series
#'
#' Grouping columns `reef_uid`, `cell_id`, `model` and `scenario` are kept
#' when present. Years with fewer than `min_days` non-missing days (e.g. the
#' current, incomplete year) are dropped; 350 keeps the 360-day years of
#' 360-day-calendar models.
#'
#' @param df Data frame with `date` and `sst`.
#' @param min_days Minimum number of days for a year to be kept.
#' @return A tibble with `year`, `n_days`, `metric` ("Annual mean",
#'   "Annual maximum") and `value`.
crw_annual_summary <- function(df, min_days = 350) {
  df %>%
    dplyr::mutate(year = as.integer(format(date, "%Y"))) %>%
    dplyr::group_by(dplyr::across(dplyr::any_of(c("reef_uid", "cell_id", "model", "scenario"))),
                    year) %>%
    dplyr::summarise(
      n_days = sum(!is.na(sst)),
      `Annual mean` = if (all(is.na(sst))) NA_real_ else mean(sst, na.rm = TRUE),
      `Annual maximum` = if (all(is.na(sst))) NA_real_ else max(sst, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::filter(n_days >= min_days) %>%
    tidyr::pivot_longer(c(`Annual mean`, `Annual maximum`),
                        names_to = "metric", values_to = "value") %>%
    dplyr::mutate(metric = factor(metric, levels = c("Annual mean", "Annual maximum")))
}

#' Multi-model summary of annual projections
#'
#' @param annual Output of `crw_annual_summary()` for projections.
#' @return A tibble per `scenario`, `year` and `metric` with the model
#'   `median`, `lo` (minimum), `hi` (maximum) and `n_models`.
crw_ensemble_summary <- function(annual) {
  annual %>%
    dplyr::group_by(scenario, year, metric) %>%
    dplyr::summarise(median = stats::median(value), lo = min(value), hi = max(value),
                     n_models = dplyr::n_distinct(model), .groups = "drop")
}

# IPCC AR6 scenario colours (as distributed by pyam).
crw_ssp_colours <- c(ssp119 = "#00acce", ssp126 = "#173c66", ssp245 = "#f69320",
                     ssp370 = "#e61d25", ssp585 = "#941b1e")
crw_ssp_labels <- c(ssp119 = "SSP1-1.9", ssp126 = "SSP1-2.6", ssp245 = "SSP2-4.5",
                    ssp370 = "SSP3-7.0", ssp585 = "SSP5-8.5")
