#### 05 - Observed and projected SST for a single reef ####
# Plots NOAA CoralTemp observations (1985-present) alongside CMIP6 model
# projections (1950-2100) for one reef, as annual mean and annual maximum SST.
#
# Requires:
#   - the GBR subset of the NOAA archive (A_scripts/03_extract_gbr.R)
#   - projections stored on their model grid, once:
#       python3 A_scripts/functions/convert_projections.py grid
#       python3 A_scripts/functions/convert_projections.py convert --workers 4
# Run from the repository root.

library(dplyr)
library(ggplot2)
invisible(lapply(list.files("A_scripts/functions", pattern = "\\.R$", full.names = TRUE), source))

# Optional overrides (otherwise taken from A_scripts/functions/crw_config.json):
# options(crw.root = "/QRISdata/Q5947/noaa")
# options(crw.projection_root = "/QRISdata/Q5947/sst_projections")

#### Choose a reef ####
reefs <- crw_reefs()
reefs %>% filter(grepl("Moore", gbr_name))
uid <- reefs %>% filter(gbr_name == "Moore Reef") %>% slice(1) %>% pull(unique_id)

#### Load and inspect ####
reef_data <- crw_load_reef(uid, reefs)
reef_data$projected %>% count(model, scenario)
range(reef_data$observed$date)

# Projected minus observed, 1985-2014 (positive = model runs warm):
crw_projection_bias(reef_data)

#### Plot ####
p <- crw_plot_reef(reef_data)
p

dir.create(file.path("D_plots", "reefs"), recursive = TRUE, showWarnings = FALSE)
ggsave(file.path("D_plots", "reefs", paste0("reef_", uid, ".png")), p,
       width = 8, height = 7, dpi = 200)

#### Every reef, one by one ####
# for (u in reefs$unique_id) {
#   d <- tryCatch(crw_load_reef(u, reefs), error = function(e) NULL)
#   if (is.null(d)) next
#   ggsave(file.path("D_plots", "reefs", paste0("reef_", u, ".png")),
#          crw_plot_reef(d), width = 8, height = 7, dpi = 200)
# }
