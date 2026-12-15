# Storm Pulse Through a Synthetic Stream Network

**Noyo River Watershed, California**  
Emelyn Balbuena · San Diego State University, Department of Geography  
GEOG 576 — Fall 2026 · December 10, 2026

![Synchronized Noyo River storm pulse animation](outputs/Noyo_Storm_Animation.gif)

[Scientific report (HTML)](index.html) · [MP4 animation](outputs/Noyo_Storm_Animation.mp4) · [Scientific metrics](outputs/metrics.csv)

The HTML report can be downloaded and opened in a browser; GitHub's file viewer is not a live HTML website. For local playback of linked assets, retain the repository folder structure.

## Research overview

This course research project integrates watershed GIS, historical hydrological observations, directed network analysis and scientific visualization to examine the January 2010 storm response of the Noyo River watershed upstream of USGS streamgage 11468500 near Fort Bragg, Mendocino County, California. A length-based synthetic routing model illustrates the timing of a common effective-precipitation signal through the stream network alongside observed discharge and hourly precipitation.

## Key results

| Metric | Result |
|---|---:|
| Watershed area | 273.05 km² |
| Directed stream reaches | 2,737 |
| First-order reaches | 1,369 |
| Strahler orders | 1–6 |
| Total network length | 798.12 km |
| Selected historical event | 1226 (precipitation rank 5) |
| Analysis window (UTC) | Jan 17–29, 2010 |
| Hourly observation window | 297 records |
| Total precipitation | 250.9 mm |
| Effective precipitation | 94.33 mm |
| Observed peak discharge | 83.53 m³/s (2,950 cfs) |
| Estimated direct runoff volume | 25.76 million m³ |
| Estimated runoff coefficient | 37.59% |
| Rainfall centroid-to-peak lag | 125.14 h |
| Animation | 424 frames, 10 fps, 42.4 s |

## Data sources and spatial methods

- [USGS Water Data](https://waterdata.usgs.gov/): observed discharge at streamgage 11468500.
- [Open-Meteo](https://open-meteo.com/): historical hourly precipitation at the gage location, used as a basin-wide proxy.
- [OpenTopography](https://opentopography.org/): 1 m elevation data used in the upstream GIS workflow.

ArcGIS Pro was used for DEM mosaicking, watershed extraction, depression filling, D8 flow direction, flow accumulation, calibrated stream extraction (55,900 cells), Strahler classification and vector network preparation. Spatial calculations use NAD83 / UTM zone 10N (EPSG:26910). The directed network was checked for connectivity and corrected outlet alignment.

Historical events were evaluated using precipitation and discharge coverage. The selected event was analyzed using straight-line baseflow separation and an event-specific runoff coefficient to estimate effective precipitation. Reach travel times are proportional to reach length; cumulative delay uses the maximum upstream delay plus the reach's own delay. The coefficient was selected to match the observed centroid-to-peak lag along the longest network path. Linear interpolation shifts the common effective-precipitation signal by fractional-hour delays.

## Repository organization

| Path | Contents |
|---|---|
| `R/` | 16 numbered R scripts, including disabled development script 13 |
| `data/inputs/` | Historical discharge (gzip CSV), precipitation and precomputed event calculations |
| `data/Noyo_Final_Project.gpkg` | Spatial network and gage outlet layers |
| `data/` | Reach tables, selected storm data, routing tables and animation states |
| `figures/` | Four scientific report figures and static animation fallback |
| `outputs/` | GIF, MP4, metrics, analysis summaries and verification tables |
| `index.qmd` | Quarto scientific report source |
| `index.html` | Rendered scientific report |
| `sessionInfo.txt` | Tested software environment |

## Reproduce the analysis

### Software

Tested on Windows 11 x64 with R 4.5.2, RStudio and Quarto CLI 1.10.18. See `sessionInfo.txt` for exact package versions. Install R and Quarto (or use RStudio with bundled Quarto), then install any missing packages:

```r
packages <- c("tidyverse", "lubridate", "igraph", "sf", "ggplot2",
              "patchwork", "ragg", "gifski", "av", "scales", "png", "knitr")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)
```

### Create an isolated workspace

Download and extract the repository. Set the R working directory to its root (the folder containing `index.qmd`). The following instructions create a new `reproduction_run` folder using only the starting inputs and scripts. They do not overwrite the published outputs. Do not run from a folder named `FINAL_PROJECT`.

```r
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
inputs <- c(
  "data/inputs/Noyo_Full_Continuous_Discharge_Cleaned.csv.gz",
  "data/inputs/Noyo_Precipitation_Data_CSV.csv",
  "data/inputs/Noyo_Full_Iterative_Event_Calculations.csv",
  "data/Noyo_Final_Reaches.csv",
  "data/Noyo_Final_Reaches_Corrected.csv",
  "data/Noyo_Final_Project.gpkg",
  "index.qmd"
)
scripts <- list.files("R", pattern = "^[0-9]{2}_.*[.]R$", full.names = TRUE)
stopifnot(all(file.exists(inputs)), length(scripts) == 16L)
run <- file.path(root, "reproduction_run")
if (file.exists(run)) stop("Choose a fresh workspace; reproduction_run already exists.")
for (d in c("R", "data/inputs", "outputs", "figures")) {
  dir.create(file.path(run, d), recursive = TRUE, showWarnings = FALSE)
}
stopifnot(all(file.copy(inputs, file.path(run, inputs))),
          all(file.copy(scripts, file.path(run, scripts))))
setwd(run)
```

### Execute the workflow

Run the following phases in order, reviewing console output after each phase. Stop and resolve any errors before continuing. Rendering the animation may require substantial time and temporary disk space.

```r
# Phase 1: scientific calculations and Strahler analysis
for (n in c(0:9, 12)) {
  f <- list.files("R", pattern = sprintf("^%02d_", n), full.names = TRUE)
  stopifnot(length(f) == 1L)
  sys.source(f, envir = new.env(parent = globalenv()))
}
```

```r
# Phase 2: animation rendering and final encoding
source("R/10_create_animation.R")
source("R/11_encode_final_animation.R")
```

```r
# Phase 3: summary metrics and report figures
source("R/14_summary_metrics.R")
source("R/15_create_report_figures.R")
```

**Do not execute Script 13.** It is retained as development history; its annotation corrections are already incorporated into Script 10.

### Render the scientific report

In RStudio, open `reproduction_run/index.qmd` and click **Render**. Alternatively, from a terminal in the reproduction workspace, run `quarto render index.qmd`. The RStudio rendering method was used successfully in testing; the separate `quarto` R package is not required. Open the resulting `index.html` and verify the figures, animation, links and report content.

## Reproducibility verification

A separate clean workspace was used to regenerate the analysis from supplied historical inputs and spatial exports. Fifteen scientific dataset comparisons passed at the specified numerical tolerance (1e-8 for the final metrics comparisons), including all 91 summary metrics. All 424 animation frames, final GIF and MP4, four scientific report figures and the Quarto report were regenerated and checked. Visual consistency and report functionality were confirmed by the author; pixel-identical graphics were not established.

The historical discharge CSV was compressed losslessly from 130.15 MiB to 4.01 MiB. Byte-level verification and R dataset comparison confirmed preservation of all 1,310,509 rows and six columns. Script 02 was updated to read the compressed input; its three regenerated storm tables matched the publication outputs. The compressed-input change was tested separately, not by repeating the entire downstream workflow.

The reproduction scope begins with the supplied historical event calculations and spatial network exports, not raw DEM processing or reconstruction of the complete historical event-detection workflow. The documented setup is adapted from the tested procedure; execution on an independent computer has not been verified.

## Scientific limitations

This model is a synthetic arrival-time visualization, not a hydraulic or flood inundation model. Gage-location precipitation is a proxy for watershed-average rainfall. A constant event runoff coefficient and straight-line baseflow separation simplify hydrological processes. The routing timescale is calibrated to the observed lag and is not independent validation of physical travel times. The model shifts a common signal without summing upstream discharge or simulating storage and attenuation. Zero pulse intensity does not imply that a physical stream has stopped flowing. The displayed discharge hydrograph is observed, not predicted.

## Citation and data rights

Balbuena, E. (2026). *Storm Pulse Through a Synthetic Stream Network: Noyo River Watershed*. GEOG 576 course research project, San Diego State University, Department of Geography.

This is course research, not a peer-reviewed journal article. A permanent archive DOI will be added after publication. Data source attribution, redistribution permissions and code licensing must be finalized before public release. Third-party datasets retain their applicable source terms; no blanket license is asserted here.
