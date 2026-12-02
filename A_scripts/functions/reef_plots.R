# Observed (NOAA CoralTemp) and projected SST for a single reef.

#' Load observed and projected SST for one reef
#'
#' Observed daily SST is read from the GBR subset of the NOAA archive at the
#' grid cell containing the reef's coordinates. Projections are read by the
#' reef's UNIQUE_ID.
#'
#' @param uid GBR reef UNIQUE_ID.
#' @param reefs Reef lookup table from `crw_reefs()`.
#' @return A list with `reef` (one-row tibble), `observed` and `projected`
#'   daily tibbles. `observed` has zero rows when the reef has no coordinates
#'   or falls on a masked (land) cell.
crw_load_reef <- function(uid, reefs = crw_reefs()) {
  uid <- format(uid, scientific = FALSE, trim = TRUE)
  reef <- reefs %>% dplyr::filter(unique_id == uid)
  observed <- tibble::tibble(date = as.Date(character()), sst = numeric())
  if (nrow(reef) == 1) {
    observed <- crw_read_points(reef$lon, reef$lat, product = "sst",
                                timeframe = "daily", region = "gbr") %>%
      dplyr::select(date, sst)
    if (!nrow(observed)) message("No observed SST at the reef's grid cell (land-masked).")
  } else {
    message("Reef ", uid, " is not in the reef lookup table; observed SST skipped.")
    reef <- tibble::tibble(unique_id = uid, reef_id = NA_character_, gbr_name = uid)
  }
  projected <- crw_read_projection(uid)
  if (!nrow(projected)) stop("No projections found for reef ", uid, ".")
  list(reef = reef, observed = observed, projected = projected)
}

#' Mean bias of projections against observations over a shared period
#'
#' @param data Output of `crw_load_reef()`.
#' @param years Years compared (default 1985-2014, the CMIP6 historical
#'   period covered by NOAA observations).
#' @return A tibble per model and metric: projected minus observed, degrees C.
crw_projection_bias <- function(data, years = 1985:2014) {
  obs <- crw_annual_summary(data$observed) %>%
    dplyr::filter(year %in% years) %>%
    dplyr::select(year, metric, observed = value)
  crw_annual_summary(data$projected) %>%
    dplyr::filter(year %in% years) %>%
    dplyr::group_by(model, year, metric) %>%
    dplyr::summarise(projected = mean(value), .groups = "drop") %>%
    dplyr::inner_join(obs, by = c("year", "metric")) %>%
    dplyr::group_by(model, metric) %>%
    dplyr::summarise(bias = mean(projected - observed), n_years = dplyr::n(),
                     .groups = "drop")
}

#' Plot observed and projected annual SST for one reef
#'
#' Lines are the multi-model median per scenario, shading the range across
#' models, and black points/line the NOAA observations.
#'
#' @param data Output of `crw_load_reef()`.
#' @return A ggplot object.
crw_plot_reef <- function(data) {
  ens <- crw_annual_summary(data$projected) %>% crw_ensemble_summary()
  obs <- crw_annual_summary(data$observed)
  reef <- data$reef
  title <- if (is.na(reef$reef_id)) reef$gbr_name else
    paste0(reef$gbr_name, " (", reef$reef_id, ")")
  n_models <- dplyr::n_distinct(data$projected$model)

  p <- ggplot2::ggplot(ens, ggplot2::aes(x = year)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi, fill = scenario),
                         alpha = 0.15) +
    ggplot2::geom_line(ggplot2::aes(y = median, colour = scenario), linewidth = 0.6) +
    ggplot2::facet_wrap(~metric, ncol = 1, scales = "free_y") +
    ggplot2::scale_colour_manual(values = crw_ssp_colours, labels = crw_ssp_labels,
                                 name = NULL) +
    ggplot2::scale_fill_manual(values = crw_ssp_colours, labels = crw_ssp_labels,
                               name = NULL) +
    ggplot2::labs(
      x = NULL, y = "SST (°C)", title = title,
      subtitle = paste0("Lines: median of ", n_models, " models; shading: model range; ",
                        "black: NOAA CoralTemp observed"),
      caption = paste0("Reef UNIQUE_ID ", reef$unique_id, "; projection cell ",
                       paste(unique(data$projected$cell_id), collapse = ", "))
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank())
  if (nrow(obs)) {
    p <- p +
      ggplot2::geom_line(data = obs, ggplot2::aes(y = value), colour = "black",
                         linewidth = 0.4) +
      ggplot2::geom_point(data = obs, ggplot2::aes(y = value), colour = "black",
                          size = 0.8)
  }
  p
}
