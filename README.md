# Plot-level satellite monitoring workflow

Reproducible workflows that turn a set of georeferenced farm polygons into clean, per-plot time
series and plot-level verdicts, using Google Earth Engine (Python) and R. The code was written
for a study of 1,512 farms in the Gezira and Gadarif states of Sudan (Ali et al., in preparation),
and is organised so that each step can be reused for other plot-level monitoring tasks, such as
checking land use on supplier plots in deforestation-free supply chains.

## What the workflow does

| Step | File | What it produces |
|---|---|---|
| 1 | `notebooks/01_landsat_plot_timeseries_GEE.ipynb` | Landsat Collection 2 Level 2 indices (NDVI, MNDWI, soil wetness) and land surface temperature for every polygon: cloud, shadow and saturation masked, 8-day composites, median over each polygon's pixels, no gap filling |
| 2 | `notebooks/02_landsat_sensor_consistency_check.ipynb` | Comparison of Landsat 7, 8 and 9 on the same plots and dates, to decide whether a cross-sensor correction is needed |
| 3 | `notebooks/03_soil_properties_per_plot_GEE.ipynb` | iSDAsoil 30 m soil properties summarised per polygon |
| 4 | `notebooks/04_travel_time_to_towns_GEE.ipynb` | Travel time from each plot to the nearest city of 50,000 people (Weiss et al., 2018 accessibility surface) |
| 5 | `R/05_distance_to_settlements.R` | Distance from each plot to the nearest settlement (GeoNames) |
| 6 | `R/06_era5_daily_per_plot.R` | Daily ERA5 maximum temperature, wind and dewpoint at each plot |
| 7 | `R/07_plot_seasons_phenology.R` | Growing-season window per plot and year (green-up, peak, end of season) from real observations only |
| 8 | `R/08_trends_and_shocks_per_plot.R` | Theil-Sen slopes and Mann-Kendall tests per plot, and departures from a baseline period |
| 9 | `R/09_map_plot_verdicts.R` | Maps of plot-level results with system-level summaries |

`R/00_paths.R` resolves every input and output path from the project folder, so no script
carries an absolute path. `R/00_figure_style.R` holds the shared figure style.

## Design choices that carry over to supply-chain monitoring

- **The plot polygon is the unit.** Every quantity is computed for one georeferenced polygon, not
  for a grid cell or an administrative region.
- **Median over the polygon.** A polygon can hold more than one land use; the median keeps a minority
  cover or an edge pixel from pulling the value.
- **No gap filling.** A date with no clear observation stays empty, so an event (for example a sudden
  loss of greenness) is never counted on a day no sensor saw.
- **Baseline against recent period.** Change is measured against each plot's own baseline, which is
  the same logic as checking land use before and after a cut-off date.
- **Sensor consistency is tested, not assumed** (step 2).

## Data

No data are included. The farm polygons and survey records are confidential. Satellite, soil and
reanalysis inputs are public and are re-extracted by the notebooks:
Landsat Collection 2 Level 2 (USGS, via Google Earth Engine), ERA5 (Copernicus Climate Data Store),
iSDAsoil, GeoNames, and the Weiss et al. (2018) travel-time surface.

To run the notebooks, set your own Earth Engine project in the first code cell
(`EE_PROJECT = "YOUR-GEE-PROJECT"`) and upload your polygons as an Earth Engine asset.

## Requirements

Python: see `requirements.txt`. R: see `R_packages.txt`.

## Citation and licence

Please cite the associated paper once published. Licence: to be added.
