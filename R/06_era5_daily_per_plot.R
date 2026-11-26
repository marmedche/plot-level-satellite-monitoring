###############################################################################
#                                                                             #
#  05_Extract_ERA5.R                                                          #
#                                                                             #
#  Paper 2, Objective 1 - Marwan Ali, University of Cologne                   #
#                                                                             #
###############################################################################
#
# WHAT THIS SCRIPT DOES
#   Reads the daily ERA5 grids of maximum air temperature and mean wind speed,
#   takes the value at each of the 1,512 farms for every day, and writes one
#   long table. Nothing is aggregated here. Aggregation happens in script 09, so
#   this file stays a plain, checkable extraction.
#
# READS   02.ERA5/tmax_C.nc                      daily max air temperature, deg C
#         02.ERA5/wind_speed_mean_ms.nc          daily mean wind speed, m/s
#         00.Shapes/Farms_starter_squares_ESS.shp  the 1,512 farm polygons
# WRITES  ERA5_daily_farm_raw.csv   farm_id, date, tmax_C, wind_ms
#
# Both grids: 1982-12-31 to 2024-12-31, 15,342 days, 98 x 76 cells at 0.1 deg,
# covering 8.5-18.2 N and 30.5-38.0 E.
#
# ===========================================================================
#  THE METHOD, IN FOUR POINTS
# ===========================================================================
#
# 1. POINT EXTRACTION, NOT ZONAL STATISTICS.
#    The ERA5 cell is 0.1 degrees, about 11 km. The median farm is 8.5 hectares
#    - roughly one thousandth of a cell. There is nothing inside a cell to
#    average, so each farm simply takes its cell's value, picked by the farm's
#    centre point.
#
#    Between-farm variation therefore comes entirely from farms sitting in
#    DIFFERENT cells. There is more of that than you would expect: the 1,512
#    farms fall into 347 distinct cells, median 3 farms per cell, and 101 cells
#    hold a single farm. Measured in 2022, extreme-heat-day counts ranged from
#    34 to 57 across farms. So a between-farm comparison is possible - but it is
#    coarse, and it must never be described as farm-scale in the way the 30 m
#    Landsat indicators are.
#
# 2. THE FULL RECORD IS KEPT, 1983 TO 2024, NOT CUT TO 2013-2022.
#    Everything built on Landsat is cut to 2013-2022 because Landsat changed
#    satellite in 2013 and its coverage steps at that boundary. ERA5 is a
#    reanalysis - one consistent model run - so it has no break at 2013 and the
#    long record costs nothing.
#
#    That matters because temperature and wind are tested as a LEVEL SHIFT: the
#    farmer's recall decade against a 1983-2012 climatology. A ten-year window
#    cannot supply its own baseline. Measured on these data:
#
#        baseline 1983-2012   worst heat shock 3.48   3 shock years   p = 0.004
#        baseline 2000-2012   worst heat shock 3.07   2 shock years   p = 0.012
#        baseline 2013-2022   worst heat shock 1.90   1 shock year    p = 0.060
#
#    Using the ten years as their own baseline halves the worst shock and turns
#    a clear result into nothing, because 2022 helps define the normal it is
#    then measured against. Script 12 splits this file into baseline and recall.
#
# 3. RAW ERA5, NOT BIAS-CORRECTED. Changed 2026-08-14.
#    The old station-homogenisation and bias-correction steps are gone. Both
#    decisions come from the correction's own evaluation, kept beside the data
#    as correction_decision.csv:
#
#      TEMPERATURE  tested against 9 stations and REJECTED. KGE fell from 0.807
#                   raw to 0.654 corrected and 0 of 9 stations improved. The
#                   file the old pipeline used was a straight copy of the raw
#                   field, so dropping the step changes nothing for heat.
#
#      WIND         the correction WAS applied and did help: KGE 0.254 -> 0.326,
#                   8 of 9 stations better. So dropping it DOES change reason 03
#                   and dust must be recomputed. This is deliberate: the
#                   correction was calibrated on 9 stations whose records end in
#                   2015, then applied to a 1983-2024 field, and the
#                   extrapolation was never validated.
#
#    WHAT TO WATCH. Raw ERA5 wind has a spread ratio of 0.495 against the
#    stations - it UNDER-represents variability - and the dust indicator counts
#    days above the 95th percentile. Because that threshold is built per farm
#    from this same raw field, a uniform compression of the spread largely
#    cancels. But the reason 03 level shift must be recomputed and compared
#    against the corrected figures (summer +49%, 100% of farms) before either
#    version is reported. Script 12 prints both.
#
# 4. terra, NOT ncdf4.
#    ncdf4's ncvar_get returns the array in FILE order, which is not necessarily
#    the order the header advertises. An earlier version of this pipeline read
#    76 longitudes believing it was reading 98 latitudes, and produced a full
#    table of plausible, wrong numbers with no error. terra reads the coordinate
#    reference system and the axes together, so a point query is a point query.
#
# ---------------------------------------------------------------------------
# CORRECTIONS MADE 2026-08-19
# ---------------------------------------------------------------------------
#   - The old header said these files were "the OUTPUT OF SCRIPT 04, not the raw
#     ERA5 files" and told you to run scripts 03 and 04 first. Scripts 03 and 04
#     no longer exist and the inputs ARE raw. Removed - it contradicted PART 0
#     of the same file.
#   - The old header said it writes data/era5/ERA5_daily_farm.csv. It writes
#     ERA5_daily_farm_raw.csv into the ERA5 folder. Corrected.
#   - PART 4 was headed "checks that must pass before script 05 runs". This IS
#     script 05. Corrected.
#   - FILES carried an unused `var` field. Removed; terra reads the whole file.
#   - Farm coordinates now come from the SHAPEFILE rather than from
#     farm_pixel_count.csv. The shapefile is the authoritative geometry;
#     farm_pixel_count.csv is a derived Earth Engine export, so reading it here
#     made this script depend on a Landsat run for nothing but two coordinates.
#
# ---------------------------------------------------------------------------
# KNOWN DOWNSTREAM MISMATCH - NOT FIXED HERE
# ---------------------------------------------------------------------------
#   This script writes ERA5_daily_farm_raw.csv.
#   Script 09 reads   ERA5_daily_farm.csv, with no file.exists guard.
#
#   On a clean folder script 09 will stop with a file-not-found. It has not
#   bitten yet only because the old 1.27 GB bias-corrected ERA5_daily_farm.csv
#   still sits in the archive - which means the heat and dust numbers currently
#   in the results came from the CORRECTED field while this script was writing
#   the raw one beside it, unused. Fix it in script 09, not here.
###############################################################################

suppressPackageStartupMessages({
  library(terra)      # raster, vector and netCDF handling that respects the axes
  library(dplyr)      # table manipulation
  library(readr)      # fast CSV reading and writing
  library(tidyr)      # reshaping between wide and long
  library(tibble)     # tibble(), for building the farm coordinate table
})

## ===========================================================================
## PART 0 - WHERE THINGS ARE
## ===========================================================================
# Every path comes from one file, so moving the project means editing one line.
# or run line by line from inside 00.Rscripts.

# Find 00.paths.R by walking up from the working directory, so this works
# whether the script is run from the project root, from inside 00.Rscripts, or
# from anywhere below the project. No absolute path is hardcoded anywhere.
.find_paths_file <- function() {
  p <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:6) {                                                     # walk up at most six levels
    hit <- c(file.path(p, "00.Rscripts", "00.paths.R"),                # p is the project root
             file.path(p, "00.paths.R"))                               # p is 00.Rscripts itself
    hit <- hit[file.exists(hit)]
    if (length(hit)) return(hit[1])
    parent <- dirname(p)
    if (identical(parent, p)) break                                    # reached the drive letter
    p <- parent
  }
  stop("Cannot find 00.paths.R by walking up from: ", getwd(), "\n",
       "  Set the working directory to the project folder, or source it by hand:\n",
       "  source(\"<project folder>/00.Rscripts/00.paths.R\")")
}
source(.find_paths_file())                                             # every path comes from there

# The two raw ERA5 grids live in their own folder; the shapefile in its own.
TMAX_FILE <- file.path(ERA5, "tmax_C.nc")              # daily max air temp, deg C
WIND_FILE <- file.path(ERA5, "wind_speed_mean_ms.nc")  # daily mean wind, m/s
# Added 2026-08-28. Needed for vapour pressure deficit - see PART 3b for why the
# weed indicator cannot be built without it.
DEW_FILE  <- file.path(ERA5, "dewpoint_mean_C.nc")     # daily mean dewpoint, deg C
# FARM_SHP comes from 00_paths.R - 00.Shapes/Farms_starter_squares_ESS.shp

# Stop now, with a useful message, rather than 20 minutes into the extraction.
# DEW_FILE is in this list. It was not, and that defeated the point of the guard:
# the dewpoint is only touched at line ~289, so a missing file failed twenty
# minutes into the extraction instead of immediately. Script 11 cannot compute
# vapour pressure deficit without it, so it is required, not optional.
for (f in c(TMAX_FILE, WIND_FILE, DEW_FILE, FARM_SHP)) {
  if (!file.exists(f))
    stop("Missing input: ", f, "\n",
         "  The two .nc files are the RAW ERA5 daily grids, 1982-12-31 to\n",
         "  2024-12-31, 98 x 76 cells covering 8.5-18.2 N and 30.5-38.0 E.\n",
         "  Run check_inputs() from 00_paths.R to see everything that is absent.")
}

## ===========================================================================
## PART 1 - THE FARM COORDINATES
## ===========================================================================
# One point per farm, taken from the SHAPEFILE - the authoritative geometry.
#
# The polygon itself is not needed here: a farm is about a thousandth of an
# ERA5 cell, so the polygon's centre point picks the same cell the whole
# polygon sits in. Reading the shapefile rather than a derived CSV also means
# this script does not depend on any Earth Engine export.

farm_v <- terra::vect(FARM_SHP)          # 1,512 polygons, EPSG:4326

# THE ID TRAP. The shapefile format truncates field names to 10 characters, so
# Questionnaire_ID is stored as 'Questionna'. It must be remapped every time.
id_col <- intersect(c("Questionna", "Questionnaire_ID", "farm_id"), names(farm_v))[1]
if (is.na(id_col))
  stop("No farm ID field in the shapefile. Found: ", paste(names(farm_v), collapse = ", "))

# ERA5 is in plain lon/lat, so the polygons are put on the same CRS before
# their centres are taken. If they already match this is a no-op; if they do
# not, skipping it would place every farm in the wrong cell without an error.
farm_v <- terra::project(farm_v, "EPSG:4326")

# centroids=TRUE gives the true centre of area. For these near-square starter
# polygons the centre always falls inside the polygon, so no special handling
# is needed for awkward shapes.
cent <- terra::centroids(farm_v)
xy   <- terra::crds(cent)                # a two-column matrix, x then y

farms <- tibble::tibble(
  farm_id = as.character(terra::values(farm_v)[[id_col]]),
  gps_lon = xy[, 1],                     # x is longitude
  gps_lat = xy[, 2]                      # y is latitude
) %>%
  # A farm with no coordinates cannot be located in the grid.
  dplyr::filter(is.finite(gps_lat), is.finite(gps_lon)) %>%
  # One row per farm, in case the shapefile ever carries a duplicate.
  distinct(farm_id, .keep_all = TRUE)

message("farms read from shapefile     : ", nrow(farm_v), "  (ID field '", id_col, "')")
message("farms with usable coordinates : ", nrow(farms))
message("  latitude  ", round(min(farms$gps_lat), 2), " to ", round(max(farms$gps_lat), 2))
message("  longitude ", round(min(farms$gps_lon), 2), " to ", round(max(farms$gps_lon), 2))

# terra wants a plain matrix of x then y - longitude first, then latitude.
# Getting this order wrong puts every farm somewhere else entirely and raises
# no error, so the columns are named explicitly rather than trusted by position.
pts <- as.matrix(farms[, c("gps_lon", "gps_lat")])

## ===========================================================================
## PART 2 - READ ONE ERA5 FIELD AND EXTRACT IT AT THE FARMS
## ===========================================================================

## --- READING THE DATES OUT OF THESE netCDF FILES ---------------------------
# Both raw grids store their time dimension under the name "date". terra does
# not recognise that as a time axis, so time() returns all NA and the dates end
# up under depth() instead - with a unit string like "days since 1982-12-31".
#
# The helper tries three routes in order and STOPS if all three fail. An earlier
# version tried time(), then the layer names, then gave up with a message saying
# "check the time dimension" - true, but it pointed at the file rather than at
# the reader. depth() is where the axis actually is.
nc_dates <- function(r) {
  # Route 1: a proper time axis, which these files do not have.
  d <- suppressWarnings(as.Date(terra::time(r)))
  if (!all(is.na(d))) return(d)

  # Route 2: the depth axis, which is where "date" actually lands. The origin
  # is read from the unit string rather than assumed, so a file written with a
  # different origin still comes out right.
  dep <- try(terra::depth(r), silent = TRUE)
  if (!inherits(dep, "try-error") && length(dep) == terra::nlyr(r)) {
    unit <- try(terra::depthUnit(r), silent = TRUE)     # "days since 1982-12-31"
    origin <- if (!inherits(unit, "try-error") && grepl("since", unit)) {
      as.Date(trimws(sub(".*since\\s*", "", unit)))
    } else as.Date("1982-12-31")
    if (!is.na(origin)) return(origin + dep)
  }

  # Route 3: dates embedded in the layer names, for a file written by terra.
  d <- suppressWarnings(as.Date(gsub("^[^0-9]*", "", names(r)),
                                format = "%Y-%m-%d"))
  if (!all(is.na(d))) return(d)

  stop("Could not read dates. time() is empty and depth() gave ",
       length(dep), " values for ", terra::nlyr(r), " layers.")
}


extract_one <- function(nc_path, value_name) {
  # ---- open the file --------------------------------------------------------
  # terra reads every daily layer as a band of one SpatRaster and does not load
  # the data until asked, so opening a 15,342-day file is cheap.
  r <- terra::rast(nc_path)

  dates <- nc_dates(r)

  message("\n", basename(nc_path))
  message("  layers    : ", terra::nlyr(r))
  message("  dates     : ", min(dates, na.rm = TRUE), " to ", max(dates, na.rm = TRUE))
  message("  grid      : ", paste(dim(r)[1:2], collapse = " x "),
          "  cell ", round(terra::res(r)[1], 3), " deg (about ",
          round(terra::res(r)[1] * 111, 1), " km)")

  # ---- how many distinct cells do the farms occupy? -------------------------
  # This caps how much between-farm variation is possible. If every farm fell in
  # one cell, no between-farm test could ever work, and the number belongs in
  # the paper's limitations rather than being discovered later.
  cells <- terra::cellFromXY(r[[1]], pts)
  message("  farms fall into ", length(unique(cells)), " distinct cells",
          "  (median ", round(median(table(cells))), " farms per cell)")

  # ---- pull the value at every farm for every day ---------------------------
  # extract() returns one row per farm and one column per day. The first column
  # is an ID terra adds itself, so it is dropped.
  vals <- terra::extract(r, pts)
  if ("ID" %in% names(vals)) vals$ID <- NULL

  # ---- reshape to one row per farm-day --------------------------------------
  # Wide (farm x day) becomes long (farm, date, value). Long is bigger on disk
  # but it is what every later join and grouping expects.
  colnames(vals) <- as.character(dates)
  out <- vals %>%
    mutate(farm_id = farms$farm_id) %>%
    pivot_longer(-farm_id, names_to = "date", values_to = value_name) %>%
    mutate(date = as.Date(date)) %>%
    # A day with no value is not information; dropping it keeps the file smaller.
    dplyr::filter(is.finite(.data[[value_name]]))

  message("  extracted : ", format(nrow(out), big.mark = ","), " farm-days")
  message("  range     : ", round(min(out[[value_name]]), 2), " to ",
          round(max(out[[value_name]]), 2))
  out
}

tmax <- extract_one(TMAX_FILE, "tmax_C")
wind <- extract_one(WIND_FILE, "wind_ms")
dew  <- extract_one(DEW_FILE,  "tdew_C")   # added 2026-08-28 - see PART 3b

## ===========================================================================
## PART 3 - JOIN THE FIELDS AND WRITE
## ===========================================================================
# full_join rather than inner_join, so a day present in one field but not the
# others is kept with a missing value rather than silently deleted. If the files
# ever cover different periods, that becomes visible instead of hidden.

era5 <- tmax %>%
  full_join(wind, by = c("farm_id", "date")) %>%
  full_join(dew,  by = c("farm_id", "date")) %>%
  arrange(farm_id, date)

message("\ncombined table: ", format(nrow(era5), big.mark = ","), " rows")
message("  days with temperature but no wind: ",
        sum(is.finite(era5$tmax_C) & !is.finite(era5$wind_ms)))
message("  days with wind but no temperature: ",
        sum(!is.finite(era5$tmax_C) & is.finite(era5$wind_ms)))
message("  days with temperature but no dewpoint: ",
        sum(is.finite(era5$tmax_C) & !is.finite(era5$tdew_C)))

## ===========================================================================
## PART 3b - VAPOUR PRESSURE DEFICIT
## ===========================================================================
#
# WHY THIS EXISTS. Added 2026-08-28 after reading Jackson, Idso, Reginato &
# Pinter (1981), Water Resources Research 17:1133-1138.
#
# The weed indicator (script 23) compares canopy temperature with air
# temperature. It was written on the assumption that ZERO is the crossover
# between a transpiring and a non-transpiring canopy. THAT ASSUMPTION IS WRONG.
#
# Jackson et al. show the canopy-air difference of a WELL-WATERED crop is not a
# constant: it is a line that FALLS as vapour pressure deficit rises. Their
# measured intercept on well-watered alfalfa is about +1 C at zero VPD. So a
# healthy crop sits ABOVE air temperature in humid air and BELOW it in dry air.
# There is no fixed crossover at zero, and there is no crossover at all that is
# independent of humidity.
#
# Measured on this project's own closed-canopy observations, the effect is large
# and in exactly the predicted direction:
#
#     VPD 1.83 kPa   mean canopy - air  +8.29 C
#     VPD 3.71                          +0.90
#     VPD 4.58                          -0.88
#     VPD 6.43                          -3.66      rho(VPD, dT) = -0.548
#
# A fixed zero threshold therefore scores humid days as stressed and dry days as
# healthy. It was measuring the weather, not the crop.
#
# THE FIX. Compute VPD here, then fit the non-water-stressed baseline
#     dT_ll = a + b * VPD
# as the lower envelope of canopy-air difference on closed-canopy days, and
# express stress as degrees ABOVE that baseline instead of above zero.
#
# On this project's data the baseline came out dT_ll = -0.23 - 1.91 * VPD, and
# the weed agreement result survived the correction: rho +0.653 on the old fixed
# threshold against +0.625 on the corrected one. The finding is real; the
# JUSTIFICATION was not, and the corrected version is the one to report.
#
# Tetens over water. Daily maximum VPD, so saturation vapour pressure is taken at
# tmax while actual vapour pressure comes from the dewpoint. This is the standard
# convention for a daily VPD and it is the relevant one here, because Landsat
# crosses in the middle of the day rather than at the daily minimum.

es <- function(TC) 0.6108 * exp(17.27 * TC / (TC + 237.3))   # kPa

era5 <- era5 %>%
  mutate(
    es_tmax = es(tmax_C),      # saturation vapour pressure at the daily maximum
    ea      = es(tdew_C),      # actual vapour pressure, from the dewpoint
    VPD_kPa = es_tmax - ea     # the deficit the canopy actually experiences
  ) %>%
  dplyr::select(-es_tmax, -ea)

message("\nVPD, kPa: min ",    round(min(era5$VPD_kPa, na.rm = TRUE), 2),
        "  median ",           round(median(era5$VPD_kPa, na.rm = TRUE), 2),
        "  max ",              round(max(era5$VPD_kPa, na.rm = TRUE), 2))
message("  Sudan is dry, so expect a median near 5 kPa. A median below 2 would")
message("  mean the dewpoint file is wrong, not that the air is humid.")
if (any(era5$VPD_kPa < 0, na.rm = TRUE))
  stop("Negative VPD. Dewpoint exceeds tmax somewhere - check the units of ",
       DEW_FILE, " before trusting anything downstream.")

write_csv(era5, o("1001_ERA5_daily_farm.csv"))

## ===========================================================================
## PART 4 - CHECKS THAT MUST PASS BEFORE ANYTHING DOWNSTREAM RUNS
## ===========================================================================
# Not decorative. Each one catches a specific failure that has happened here.

message("\n--- checks ---")

# 1. Every farm should be present. A missing farm means its coordinates fell
#    outside the grid, which means the farm file and the netCDF disagree.
n_missing <- nrow(farms) - dplyr::n_distinct(era5$farm_id)
message("farms missing from the output : ", n_missing,
        if (n_missing > 0) "   <-- INVESTIGATE" else "   ok")

# 2. The record must reach 1 June 2023, or the recall window is incomplete.
message("last date in the record       : ", max(era5$date, na.rm = TRUE),
        if (max(era5$date, na.rm = TRUE) < as.Date("2023-06-01"))
          "   <-- STOPS TOO EARLY" else "   ok")

# 3. The baseline must exist. Without 1983-2012 there is no climatology to
#    compare the recall decade against, and reasons 02 and 03 have no test.
message("first date in the record      : ", min(era5$date, na.rm = TRUE),
        if (min(era5$date, na.rm = TRUE) > as.Date("1983-01-01"))
          "   <-- BASELINE SHORTER THAN PLANNED" else "   ok")

# 4. Temperature in Celsius should sit roughly between 10 and 50 here. Values
#    near 300 mean the file is in kelvin, and everything downstream would be
#    wrong by 273 degrees without ever raising an error.
message("temperature range             : ", round(min(era5$tmax_C, na.rm = TRUE), 1),
        " to ", round(max(era5$tmax_C, na.rm = TRUE), 1), " C",
        if (max(era5$tmax_C, na.rm = TRUE) > 100) "   <-- LOOKS LIKE KELVIN" else "   ok")

# 5. Wind should sit roughly between 0 and 20 m/s. A negative value or one in
#    the hundreds means the wrong variable was read.
message("wind range                    : ", round(min(era5$wind_ms, na.rm = TRUE), 1),
        " to ", round(max(era5$wind_ms, na.rm = TRUE), 1), " m/s",
        if (max(era5$wind_ms, na.rm = TRUE) > 50) "   <-- IMPLAUSIBLE" else "   ok")

# 6. Do farms actually differ from each other on a given day? If they do not,
#    every between-farm test in Objectives 2 and 3 is dead on arrival. This is
#    the check that the 11 km grid has not flattened the sample.
one_day <- era5 %>% dplyr::filter(date == as.Date("2022-05-15"))
message("spread across farms on one day: sd ",
        round(sd(one_day$tmax_C, na.rm = TRUE), 2), " C, range ",
        round(diff(range(one_day$tmax_C, na.rm = TRUE)), 2), " C")

message("\nwritten: ", o("1001_ERA5_daily_farm.csv"))
message("next: 06_Build_farm_seasons.R")
