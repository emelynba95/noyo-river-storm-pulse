# Data sources and attribution

Project: *Storm Pulse Through a Synthetic Stream Network*  
Author: Emelyn Balbuena (2026)

## USGS stream discharge

U.S. Geological Survey (USGS), National Water Information System, station 11468500, Noyo River near Fort Bragg, California. Historical instantaneous discharge (parameter 00060), nominally 15-minute observations. [Station record](https://waterdata.usgs.gov/monitoring-location/11468500/). [USGS copyright and credits](https://www.usgs.gov/information-policies-and-instructions/copyrights-and-credits).

Federally produced USGS data are generally public domain in the United States; any separately identified third-party rights remain applicable. Credit USGS as the source. The project cleans, subsets, converts and aggregates observations, and derives storm statistics and runoff estimates. These processed products are not official USGS analyses. Retain source approval-status information where supplied.

## Open-Meteo historical precipitation

Open-Meteo, [Historical Weather API](https://open-meteo.com/en/docs/historical-weather-api). Historical hourly precipitation at the gage location, used as a watershed-wide proxy rather than a measured basin average. Data attribution: Open-Meteo, [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), subject to any applicable underlying provider attribution. The project subsets, converts units, synchronizes and scales precipitation to estimate effective precipitation. The exact underlying weather model and original request parameters have not been independently confirmed; do not infer a specific reanalysis product from this record.

## Elevation and stream network

U.S. Geological Survey (USGS), 3D Elevation Program (3DEP), one-meter DEM products. [USGS 3DEP](https://www.usgs.gov/3d-elevation-program). Original tile names and local folder indicate the California FEMA Region 9 Mendocino 2017 project. Related collection records: [OpenTopography USGS collection](https://portal.opentopography.org/usgsDataset?dsid=USGS_LPC_CA_FEMA_R9_Mendocino_HF_2017_LAS_2018) and [NOAA elevation metadata](https://www.fisheries.noaa.gov/inport/item/79226). Exact original download job and collection DOI were not preserved in the supplied mosaic metadata; these collection links are candidate lineage references, not proof of the exact download. No unverified DOI is assigned.

The supplied ArcGIS mosaic metadata confirms one-meter cells, NAD83 / UTM zone 10N (EPSG:26910), and Mosaic to New Raster processing on October 29, 2026, using two USGS one-meter raster inputs. The author derived the watershed and directed stream network using GIS processing. Federally produced USGS elevation data are generally public domain, subject to any source-specific third-party notices. Raw DEM rasters are not included in the publication package.

## Reuse and reproducibility

Original code is MIT licensed; original research content is CC BY 4.0. Source data retain their original rights and attribution requirements. See `LICENSE` and `LICENSE-CONTENT.md`. Consult source records for current terms and any additional attribution requirements. The included processed inputs and spatial network support reproduction of the R analysis; rebuilding the GIS network from raw elevation data is outside the tested reproduction scope. A repository URL and archive DOI may be added after publication.
