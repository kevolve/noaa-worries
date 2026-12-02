# NO(AA) worries

Tools for keeping a compact local copy of NOAA Coral Reef Watch (CRW) 5 km products and working with it in R: CoralTemp sea surface temperature (SST), degree heating weeks (DHW) and their monthly and annual summaries.

<p align="center">
<img src="D_plots/moore_reef_temp_animated.gif" alt="Moore Reef SST" width="450"/>
</p>

## How it works

| Step | Tool | Result |
|---|---|---|
| Download, verify (md5), convert | `A_scripts/functions/crw_archive.py update` | one parquet file per NOAA file |
| Regional subset | `crw_archive.py extract` | per-year files sorted for time series |
| Read, extract points, heat stress | R functions in `A_scripts/functions/` | tibbles / Arrow datasets |

Python is needed only to build the archive (R cannot yet write the parquet encoding used). Reading needs only R with `arrow`.

## Archive format

Each file holds ocean cells only, as three columns:

| Column | Type | Meaning |
|---|---|---|
| `date` | date | day of the layer (first day for monthly and annual files) |
| `cell_id` | int32 | `iy * 7200 + ix` on the global 0.05° grid |
| `<product>_x100` | int16 | value × 100, e.g. `sst_x100 = 2815` is 28.15 °C |

Cell centres: `lon = -179.975 + 0.05 * ix`, `lat = 89.975 - 0.05 * iy`, where `ix = cell_id %% 7200` and `iy = cell_id %/% 7200`. Files use zstd compression with delta-encoded integers, about 22% smaller than the NOAA NetCDF files (measured on 35 annual SST files), and convert back to the original values exactly.

```
<root>/
  daily/<product>/year=YYYY/<product>_YYYYMMDD.parquet
  monthly/<product>/year=YYYY/<product>_YYYYMM.parquet
  annual/<product>/<product>_YYYY.parquet
  climatology/climatology.parquet
  regions/<region>/<timeframe>/<product>/<product>_<region>_YYYY.parquet
  regions/<region>/cells.parquet        cell_id, lon, lat
  manifest/manifest.parquet             source file, md5, date ingested
  raw/                                  NetCDF files (kept only with --keep-raw)
```

## Setup

1. Clone the repository and work from its root.
2. Activate the environment: `source A_scripts/environment/activate_env.sh`. This:
   - on the HPC (where environment modules exist) runs `module purge`, then loads `miniforge/25.3.0-3` and `r/4.4.0-gfbf-2023a`; other module names can be set with `CRW_CONDA_MODULE` and `CRW_R_MODULE`;
   - creates a conda environment named `crw` from `environment.yml` on first use (Python with numpy, netCDF4 and pyarrow), then activates it;
   - places the environment in `~/.conda/envs` when conda's own folder is read-only (as with an HPC module); `CRW_CONDA_ENVS_DIR` sets another location;
   - checks the required packages and prints the install command for any that are missing.
3. Set the data root. The first existing path under `roots` in `A_scripts/functions/crw_config.json` is used (`/QRISdata/Q5947/noaa` on the HPC, `/Users/uqkbairo/MODRRAP/noaa` locally). Override with the `CRW_ROOT` environment variable or `--root`.
4. Check the environment and server: `python3 A_scripts/functions/crw_archive.py check --network`

R packages are installed once into the R library in use: `install.packages(c("arrow", "dplyr", "tidyr", "jsonlite", "tibble", "ggplot2"))`.

Without conda, set `CRW_SKIP_CONDA=1` before sourcing and install the Python packages with `python3 -m pip install -r A_scripts/functions/requirements.txt`. Every `crw_archive.py` command also checks the Python packages itself before running.

## Building and updating

```bash
CRW="python3 A_scripts/functions/crw_archive.py"
$CRW update --product sst dhw --timeframe daily --years 1985-2026 --workers 8
$CRW update --product sst dhw --timeframe monthly annual
$CRW update --timeframe climatology
$CRW extract --region gbr --product sst dhw --timeframe daily monthly annual
$CRW status
```

`update` compares the NOAA server listing with the archive and fetches only missing files, so the same command builds the archive the first time and keeps it current afterwards. `--dry-run` lists what would be fetched. On an HPC, submit `B_hpc/update_archive.slurm` after adding the cluster's account and partition lines; the job activates the conda environment itself.

The same steps are available from R: see `A_scripts/01_check_environment.R` to `A_scripts/04_read_and_dhw.R`.

## Reading in R

```r
library(dplyr)
invisible(lapply(list.files("A_scripts/functions", pattern = "\\.R$", full.names = TRUE), source))

# Daily SST at a coordinate, from the GBR subset
sst <- crw_read_points(lon = 146.23, lat = -16.87, product = "sst",
                       timeframe = "daily", region = "gbr")

# Lazy access to a whole dataset
crw_open("sst-mean", "annual", region = "gbr") %>%
  filter(date >= as.Date("2010-01-01")) %>%
  collect() %>%
  crw_scale()
```

## Reef projections

Daily SST projections per reef (5 CMIP6 models × SSP scenarios, 1950–2100) come from S2P3-R v2.0 downscaling (McWhorter et al. 2022, *Global Change Biology* 28:5768–5780). The source CSVs (`projection_roots` in `crw_config.json`) hold one row per reef, but every reef in the same model grid cell has an identical series: 3,884 reefs share 753 series.

The series are stored once per grid cell:

```bash
python3 A_scripts/functions/convert_projections.py grid              # once: reef -> cell tables
python3 A_scripts/functions/convert_projections.py convert --workers 4
```

| Output (`<projections>/grid/`) | Contents |
|---|---|
| `cells.csv` | `cell_id`, cell-centre `lon`/`lat`, number of reefs, placement quality |
| `reef_cells.csv` | `reef_uid` → `cell_id` |
| `cell_noaa.csv` | `cell_id` → the 4 NOAA CoralTemp `cell_id`s it covers |
| `data/model=<m>/scenario=ssp<x>/sst.parquet` | `cell_id`, `date`, `sst_x100` |

Grid: regular 0.1° cells centred on multiples of 0.1° over 142–157 E, 30–10 S; `cell_id = iy * 151 + ix`, `lon = 142.0 + 0.1 * ix`, `lat = -30.0 + 0.1 * iy`. Cell edges coincide with NOAA cell edges, so each projection cell covers exactly 2 × 2 NOAA cells. The grid and each series' cell were inferred from the data: series are placed so their reefs are as close as possible to the cell centre, each series on its own cell; for 90% of reefs the assigned cell is then the nearest occupied cell. `convert` stops if any reef's series differs from the rest of its cell. Each 1.26 GB CSV becomes ~36 MB (exact values). UKESM1-0-LL uses a 360-day calendar: 360 values per year on Gregorian labels (2 Jan to 27 Dec).

`A_scripts/05_plot_reef_projections.R` plots one reef: annual mean and annual maximum SST, NOAA observations in black, and per scenario the multi-model median (line) and model range (shading); it prints each model's mean projected-minus-observed difference for 1985–2014. Functions: `crw_reefs()`, `crw_read_projection()` (by reef), `crw_read_projection_cells()` (by cell), `crw_projection_cells()`, `crw_load_reef()`, `crw_annual_summary()`, `crw_projection_bias()`, `crw_plot_reef()`.

## Degree heating weeks

`crw_hotspot()` and `crw_dhw()` follow the CRW v3.1 definitions:

- HotSpot: `HS = SST - MMM`, with negative values set to 0, where MMM is the maximum monthly mean climatology of the cell.
- DHW: sum over the 84 days (12 weeks) ending on a given day of `HS / 7`, counting only days with `HS >= 1 °C`. Units are °C-weeks.

Sources: [CRW 5 km methodology](https://coralreefwatch.noaa.gov/product/5km/methodology.php); Liu et al. (2014) *Remote Sensing* 6:11579–11606; Skirving et al. (2020) *Remote Sensing* 12:3856.

## Repository layout

| Path | Contents |
|---|---|
| `A_scripts/` | numbered example workflows |
| `A_scripts/functions/` | R functions, `crw_archive.py`, `crw_config.json`, `requirements.txt` |
| `A_scripts/environment/` | `activate_env.sh`, sourced to create/activate the conda environment |
| `A_scripts/legacy/` | superseded scripts |
| `environment.yml` | conda environment definition |
| `B_hpc/` | SLURM job template |
| `C_gbr/` | GBR reef coordinates with matching `cell_id` (`gbr_reefs.csv`); larger local files are not tracked |
| `D_plots/` | figures |

All commands and scripts are run from the repository root.
