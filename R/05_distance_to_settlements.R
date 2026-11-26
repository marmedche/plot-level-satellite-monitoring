###############################################################################
#                                                                             #
#  09b.Extract_market_access.R                                                 #
#                                                                             #
#  Distance from each farm to the nearest SETTLEMENT, at several population    #
#  thresholds, using the GeoNames gazetteer.                                   #
#                                                                             #
#  The headline column is km_anyplace: the distance to the nearest GeoNames     #
#  feature of class P, which is every populated place with no population        #
#  threshold, so a hamlet counts the same as a city. Settlement, never         #
#  "village" and never "town" - both imply a size this measure does not use.   #
#                                                                             #
#  RUNS AFTER 09a. Slot 09 is in two parts, in the order the data was made:   #
#    09a.Extract_travel_time.ipynb  Earth Engine, writes                      #
#                                   09a01_farm_travel_time.csv.                #
#                                   the farm centroids and the Weiss travel    #
#                                   time. THIS SCRIPT READS THAT FILE.         #
#    09b (this script)              the gazetteer distances, writes            #
#                                   farm_market_access.csv.                    #
#                                                                              #
#  Moved here from 01.Scratch_code on 2026-11-06. Slot 09 previously held      #
#  09.Extract_market_access.ipynb, which built towns from a population raster. #
#  That method failed, is recorded as failure 3 below, and now sits in         #
#  Archive/DEAD_09.Extract_market_access_population_grid.ipynb. This script is #
#  the one that produced farm_market_access.csv.                               #
#                                                                             #
#  Evidence for reason_07 "inferior seed" (certified seed unobtainable or not #
#  stocked nearby) and its mirror reason_08 "no access to improved seeds".    #
#                                                                             #
#  Paper 2 - Marwan Ali, University of Cologne                                #
#                                                                             #
###############################################################################
#
# ---------------------------------------------------------------------------
# WHY THIS IS DONE HERE AND NOT IN EARTH ENGINE
# ---------------------------------------------------------------------------
# Three GEE attempts failed, for three different reasons, and none of them was
# about the science:
#
#   1. Weiss et al. travel-time-to-cities worked, but is fixed at cities of
#      >= 50,000 people. Across Gezira and Gadarif that is eight or nine towns,
#      so it measures distance to a regional capital, not to somewhere selling
#      seed. It also returns an anonymous number of minutes - no way to check
#      which town it pointed at.
#   2. The MAP friction surface needed to rebuild that at other thresholds is
#      CORRUPTED in Google's catalogue. Metadata loads; pixels return
#      "Asset ... is corrupted". Not repairable from our side.
#   3. Building towns from a population raster produced nonsense - reprojecting
#      a population COUNT raster across coordinate systems resamples it and
#      destroys the totals, giving 1.13 people per 5 km and negative values.
#
# A gazetteer removes all three problems at once. GeoNames lists every
# populated place in Sudan with coordinates, a feature code and a population
# estimate. Distance to the nearest town above any threshold is then simple
# arithmetic, it runs in seconds, and - most usefully - it returns the town's
# NAME so the result can be checked against local knowledge.
#
# WHAT IS LOST: travel time. Distance ignores roads, so a farm 20 km away across
# roadless clay looks closer than one 40 km along a highway. This matters less
# here than it would elsewhere: Gezira and Gadarif are flat clay plains with no
# terrain barriers. The already-extracted Weiss travel time at the 50 km
# threshold is used below to MEASURE how good a substitute distance is in this
# landscape, rather than assuming it.
#
# ---------------------------------------------------------------------------
# WHAT YOU NEED TO DOWNLOAD  (one file, about 2 MB)
# ---------------------------------------------------------------------------
#   https://download.geonames.org/export/dump/SD.zip
#   Unzip it and put SD.txt in:  Paper_2/GeoNames/SD.txt
#
#   Tab-delimited, no header. Columns are documented at
#   https://download.geonames.org/export/dump/readme.txt
#   Licence: CC-BY 4.0. Cite as GeoNames (geonames.org).
#
# ---------------------------------------------------------------------------
# THE POPULATION FIELD IS THE WEAK POINT, AND IT IS HANDLED EXPLICITLY
# ---------------------------------------------------------------------------
# GeoNames population is incomplete: many genuine villages carry 0, meaning
# "unknown", not "empty". Sudan's last census was 2008, so recorded figures are
# also old. Two defences:
#
#   (a) Thresholds are applied only to places with a RECORDED population > 0.
#       Places with 0 are excluded from those tiers rather than treated as tiny.
#   (b) A parallel measure uses the FEATURE CODE instead of population. PPLA,
#       PPLA2 and PPLA3 are administrative seats - a locality or district
#       capital almost always holds a market and an agro-dealer regardless of
#       what population GeoNames records. This is the more reliable indicator of
#       "a place where seed is sold", and it does not depend on the population
#       field at all.
#
# If the two disagree, prefer the admin-seat measure and say so.
#
# ---------------------------------------------------------------------------
# INPUT   01.Inputs/1.6 National context/10.GeoNames_SD.txt
#         01.Inputs/1.4 Satellite/market_access/09a01_farm_travel_time.csv
#                                  (farm centroids + Weiss travel time, from 09a)
#         02.Outputs/2.1 .../0106_survey_all_compact.csv   (the citations)
# OUTPUT  02.Outputs/2.5 .../09b01_farm_market_access.csv
#                 per farm, every threshold and the name of the nearest place.
#                 Scripts 13, 18 and 21 read it.
#         02.Outputs/2.5 .../09b02_market_access_tests.csv
#                 the reason_07 and reason_08 results.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr); library(purrr)
})

# ---------------------------------------------------------------------------
# PATHS. Repointed to the merged project 2026-11-06, when this script was moved
# out of 01.Scratch_code and into slot 09.
#
# It had three hardcoded "<local path>" paths, which is
# where it was written and is not the project. Everything now comes from
# 00.paths.R, found by walking up from the working directory, so no absolute
# path is left in this file. Same resolver as every other script here.
# ---------------------------------------------------------------------------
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

# The gazetteer. It sits with the other national context files, not with the
# satellite exports, because it is a download from geonames.org and not a GEE
# product. Both the merged name and the raw download name are accepted.
GN <- local({
  cand <- c(file.path(IN_NATIONAL, "10.GeoNames_SD.txt"),              # the merged name
            file.path(IN_NATIONAL, "SD.txt"),                          # the raw download
            file.path(INPUTS, "GeoNames", "SD.txt"))                   # the old flat home
  hit <- cand[file.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})

if (!file.exists(GN))
  stop("GeoNames file not found at ", GN,
       "\n  Download https://download.geonames.org/export/dump/SD.zip,",
       "\n  unzip, and place SD.txt there as 10.GeoNames_SD.txt.")

# WHERE THINGS GO. One rule: inputs in 01.Inputs, outputs in 02.Outputs.
#
# CORRECTED 2026-11-06. farm_market_access.csv was written into the INPUT folder,
# on the reasoning that scripts 13, 18 and 21 read it. That reasoning is wrong:
# those scripts read the outputs of other scripts all the time. It is made here,
# so it is an output, and it goes to 02.Outputs/2.5 numbered by this script.
#
# ACC_DIR is INPUT only: the Earth Engine travel-time export from 09a.
ACC_DIR <- file.path(IN_SATELLITE, "market_access")
dir.create(ACC_DIR, recursive = TRUE, showWarnings = FALSE)

# Both outputs go to section 2.5, numbered by this script.
OUT <- OUT_D2

## ===========================================================================
## PART 1 - READ THE GAZETTEER
## ===========================================================================
GN_COLS <- c("geonameid","name","asciiname","alternatenames","lat","lon",
             "fclass","fcode","country","cc2","adm1","adm2","adm3","adm4",
             "population","elevation","dem","timezone","moddate")

gn <- read_tsv(GN, col_names = GN_COLS, quote = "", show_col_types = FALSE,
               progress = FALSE, guess_max = Inf)

# fclass "P" = city, village, populated place. Everything else (streams,
# buildings, farms, administrative areas) is irrelevant here.
places <- gn %>%
  dplyr::filter(fclass == "P", is.finite(lat), is.finite(lon)) %>%
  dplyr::select(name, asciiname, lat, lon, fcode, population, adm1)

message("GeoNames Sudan: ", nrow(gn), " features | ",
        nrow(places), " populated places")
message("  with a recorded population > 0: ", sum(places$population > 0),
        " (", round(100 * mean(places$population > 0)), "%)")
message("\n  feature codes present:")
print(places %>% dplyr::count(fcode, sort = TRUE) %>% head(10) %>% as.data.frame(),
      row.names = FALSE)
message("\n  ten largest places:")
print(places %>% arrange(desc(population)) %>%
        dplyr::select(name, lat, lon, fcode, population) %>% head(10) %>%
        as.data.frame(), row.names = FALSE)

## ===========================================================================
## PART 2 - FARM COORDINATES
## ===========================================================================
# Taken from an existing export rather than re-reading the shapefile, so the
# farm ids line up with everything else already computed.
# 09a01_farm_travel_time.csv is the Earth Engine export from 09a: the farm centroids,
# State, the farm ID, and the Weiss travel time in its `median` column.
#
# RENAMED 2026-11-06. It arrived from Earth Engine as ACCESS_market.csv, which
# sat one letter away from this script's own output, farm_market_access.csv.
# Two files, nearly one name. Every other input in 1.4 Satellite is farm_*, so
# this one is too, and it carries the 09a prefix so the file says which script
# made it. The older names are still accepted, so a tree that has not been
# renamed yet still runs.
TT_FILE <- local({
  want <- file.path(ACC_DIR, "09a01_farm_travel_time.csv")   # named by the script that makes it

  # Searched in order: the name it should have, the raw Earth Engine name, then
  # the two folders in the old audit project where the export has lived. The
  # last two are there so this script runs on a tree where the file has not
  # been copied across yet, which is the normal state right after the merge.
  cand <- c(want,
            file.path(ACC_DIR, "farm_travel_time.csv"),      # before the 09a prefix
            file.path(ACC_DIR, "ACCESS_market.csv"),         # the raw Earth Engine name
            file.path(DATA_ROOT, "2_data", "P2_soil_openlandmap", "ACCESS_market.csv"),
            file.path(DATA_ROOT, "01.Data", "ACCESS_market.csv"),
            file.path(DATA, "ACCESS_market.csv"),
            file.path(GEE, "04.MarketAccess", "ACCESS_market.csv"))

  hit <- cand[file.exists(cand)]
  if (!length(hit))
    stop("No travel-time export found. Looked for:\n  ",
         paste(cand, collapse = "\n  "),
         "\n  It is written by 09a.Extract_travel_time.ipynb.")
  found <- hit[1]

  # If it was found outside the merged project, copy it in under the right name,
  # so the next run finds it locally and the project stops depending on the old
  # tree. Copying is safer than reading it in place: the old project can be
  # moved or deleted without silently breaking this script.
  if (!identical(normalizePath(found,   winslash = "/", mustWork = FALSE),
                 normalizePath(want,    winslash = "/", mustWork = FALSE))) {
    ok <- file.copy(found, want, overwrite = TRUE)
    if (ok) {
      message("copied into the project: ", found, "\n  -> ", want)
      found <- want
    } else {
      warning("Could not copy ", found, " to ", want,
              ". Reading it in place for this run.", call. = FALSE)
    }
  }
  found
})
message("travel time read from: ", TT_FILE)
acc <- read_csv(TT_FILE, show_col_types = FALSE, progress = FALSE,
                guess_max = Inf)
farms <- acc %>%
  transmute(farm_id = Questionna, lat = gps_lat, lon = gps_lon,
            state = State,
            weiss_tt_50k = suppressWarnings(as.numeric(median))) %>%
  dplyr::filter(is.finite(lat), is.finite(lon))
message("\nfarms with coordinates: ", nrow(farms))

## ===========================================================================
## PART 3 - NEAREST TOWN AT EACH DEFINITION
## ===========================================================================
# Haversine great-circle distance. Vectorised over all places for one farm at a
# time: 1,512 farms x a few thousand places is trivial.
hav_km <- function(lat1, lon1, lat2, lon2) {
  R <- 6371; p <- pi / 180
  dlat <- (lat2 - lat1) * p; dlon <- (lon2 - lon1) * p
  a <- sin(dlat/2)^2 + cos(lat1*p) * cos(lat2*p) * sin(dlon/2)^2
  2 * R * asin(pmin(1, sqrt(a)))
}

nearest_to <- function(sub, tag) {
  # sub: the subset of places defining this tier
  if (!nrow(sub)) {
    message("  ", tag, ": no places in this tier - skipped")
    return(NULL)
  }
  res <- map_dfr(seq_len(nrow(farms)), function(i) {
    d <- hav_km(farms$lat[i], farms$lon[i], sub$lat, sub$lon)
    j <- which.min(d)
    tibble(farm_id = farms$farm_id[i],
           km = d[j], town = sub$name[j], town_pop = sub$population[j])
  })
  names(res)[-1] <- paste0(c("km_", "town_", "pop_"), tag)
  message(sprintf("  %-12s %4d places | median distance %5.1f km",
                  tag, nrow(sub), median(res[[2]], na.rm = TRUE)))
  res
}

message("\nnearest town by POPULATION threshold:")
POP_TIERS <- c(1000, 5000, 10000, 20000, 50000)
pop_res <- map(POP_TIERS, function(t)
  nearest_to(dplyr::filter(places, population >= t), paste0(t/1000, "k")))

# ADMIN-SEAT tiers - independent of the population field
#   PPLA  = seat of a first-order admin division (state capital)
#   PPLA2 = second-order (locality capital)
#   PPLA3 = third-order (administrative unit centre)
message("\nnearest town by ADMINISTRATIVE ROLE (population field not used):")
adm_res <- list(
  nearest_to(dplyr::filter(places, fcode %in% c("PPLA", "PPLA2", "PPLA3")), "admseat"),
  nearest_to(dplyr::filter(places, fcode %in% c("PPLA", "PPLA2")),          "admmajor"),
  nearest_to(places,                                                  "anyplace"))

access <- reduce(compact(c(pop_res, adm_res)), full_join, by = "farm_id") %>%
  left_join(farms, by = "farm_id")

write_csv(access, file.path(OUT, "09b01_farm_market_access.csv"))

## ===========================================================================
## PART 4 - IS DISTANCE AN ACCEPTABLE STAND-IN FOR TRAVEL TIME?
## ===========================================================================
# Weiss et al. travel time at the 50k threshold was already extracted and it
# does compute. Our km_50k is the straight-line version of the same quantity, so
# their correlation measures how much road connectivity matters in this
# landscape. A high correlation licenses using distance at the smaller
# thresholds where no travel-time product exists.
if ("km_50k" %in% names(access)) {
  ok <- access %>% dplyr::filter(is.finite(km_50k), is.finite(weiss_tt_50k))
  r  <- cor(ok$km_50k, ok$weiss_tt_50k, method = "spearman")
  message("\n--- distance vs travel time, both at the 50k threshold ---")
  message("  spearman rho = ", round(r, 3), "   n = ", nrow(ok))
  message(if (r > 0.8)
    "  -> distance tracks travel time closely here; using it at smaller\n     thresholds is defensible."
    else
    "  -> they diverge; roads matter more than expected, so distance-based\n     results at the smaller thresholds need that caveat stated.")
}

## ===========================================================================
## PART 5 - THE TEST
## ===========================================================================
# reason_07 and reason_08 are near-synonyms (OR 34.8, phi 0.69 among decliners),
# so each is tested separately and then as a combined construct. Agreement
# across the two is the validation; the threshold series is the substance.
#
# THE PREDICTION: if certified seed is unobtainable nearby, farms citing the
# reason should be FARTHER from towns. A positive effect size below means the
# evidence agrees with the farmer.
# SURVEY_COMPACT: script 01 writes this into 02.Outputs/2.1.
sv <- read_csv(SURVEY_COMPACT,
               show_col_types = FALSE, progress = FALSE, guess_max = Inf)
dat <- access %>%
  left_join(sv %>% dplyr::select(farm_id = Questionnaire_ID, system = system3,
                          decline_yes, reason_07, reason_08),
            by = "farm_id") %>%
  dplyr::filter(decline_yes == 1) %>%
  mutate(seed_both = as.integer(reason_07 == 1 & reason_08 == 1),
         seed_none = as.integer(reason_07 == 0 & reason_08 == 0))

# MINIMUM GROUP SIZE, and what happens below it. Changed 2026-11-06.
#
# This used to return NULL for any group under 20, so the row simply vanished.
# Mechanized rainfed has 11 farmers citing inferior seed out of 335, so the
# whole system disappeared from the output with no trace, and a reader would
# have taken its absence for a null. A dropped test and a null are not the same
# statement (CLAUDE.md 5j). The row is now kept with its counts and the reason
# it was not computed.
MIN_GROUP <- 20            # fewest citers, or non-citers, for a test to be run
MDE_WORTH <- 0.20          # the rank-biserial this design should be able to see
ALPHA     <- 0.05

test_one <- function(df, dist_col, reason_col, system_label) {
  x <- df[[dist_col]][df[[reason_col]] == 1]
  y <- df[[dist_col]][df[[reason_col]] == 0]
  x <- x[is.finite(x)]; y <- y[is.finite(y)]
  n1 <- length(x); n2 <- length(y)

  # Too thin to test. Keep the row so the exclusion is visible, not silent.
  if (n1 < MIN_GROUP || n2 < MIN_GROUP)
    return(tibble(system = system_label, reason = reason_col, measure = dist_col,
                  n_cited = n1, n_not = n2,
                  med_cited = if (n1) round(median(x), 1) else NA_real_,
                  med_not   = if (n2) round(median(y), 1) else NA_real_,
                  diff_km = NA_real_, p = NA_real_, effect = NA_real_,
                  mde = NA_real_, label = "not tested, too few farmers"))

  w  <- suppressWarnings(wilcox.test(x, y))
  # rank-biserial: positive = citers are FARTHER = agrees with the farmer
  rb <- 2 * w$statistic / (n1 * n2) - 1

  # SMALLEST RANK-BISERIAL THIS COMPARISON COULD HAVE FOUND, at 80% power.
  # Normal approximation to the Mann-Whitney statistic. Without it a p above
  # 0.05 cannot be read: it may mean the effect is absent, or only that the
  # groups were too small to see it.
  mde <- (qnorm(1 - ALPHA / 2) + qnorm(0.80)) *
         sqrt((n1 + n2 + 1) / (3 * n1 * n2))

  tibble(system = system_label, reason = reason_col, measure = dist_col,
         n_cited = n1, n_not = n2,
         med_cited = round(median(x), 1), med_not = round(median(y), 1),
         diff_km = round(median(x) - median(y), 1),
         p = w$p.value, effect = round(unname(rb), 3),
         mde = round(mde, 3), label = NA_character_)
}

MEASURES <- intersect(c("km_1k","km_5k","km_10k","km_20k","km_50k",
                        "km_admseat","km_admmajor","km_anyplace"), names(dat))

# ALL THREE SYSTEMS. Changed 2026-11-06.
#
# This read `sys = c("Traditional", "Irrigated")`, with the comment "Paper 1
# retained reason_07 in Traditional and Irrigated only". That filter came from
# Paper 1's variable selection and was never revisited for the merged paper,
# where scripts 01 to 06 drop mechanized from nothing. Excluding a system
# before testing it decides the answer in advance. The systems are taken from
# the data, and the power label below reports which of them could be resolved.
SYSTEMS <- sort(unique(dat$system[!is.na(dat$system)]))
message("systems tested: ", paste(SYSTEMS, collapse = ", "))

results <- expand_grid(sys = SYSTEMS,
                       rc  = c("reason_07", "reason_08", "seed_both"),
                       mz  = MEASURES) %>%
  pmap_dfr(function(sys, rc, mz) {
    d <- dplyr::filter(dat, system == sys)
    if (rc == "seed_both") d <- dplyr::filter(d, seed_both == 1 | seed_none == 1)
    test_one(d, mz, if (rc == "seed_both") "seed_both" else rc, sys)
  })

# Holm within each system, over the tests that were actually run. A row that
# was not tested carries no p value and so takes no share of the correction.
results <- results %>%
  group_by(system) %>%
  mutate(p_holm = ifelse(is.na(p), NA_real_, p.adjust(p, method = "holm"))) %>%
  ungroup() %>%
  mutate(across(c(p, p_holm), ~ signif(.x, 3)),
         # THREE LABELS, never just "null" (CLAUDE.md 5j):
         #   effect        survives the correction
         #   clean null    enough power, and the effect sits near zero
         #   underpowered  could not have detected a rank-biserial of 0.20
         #   not tested    fewer than MIN_GROUP farmers on one side
         label = dplyr::case_when(
           !is.na(label)                      ~ label,
           !is.na(p_holm) & p_holm < ALPHA    ~ "effect",
           mde <= MDE_WORTH                   ~ "clean null",
           TRUE                               ~ "underpowered"))

write_csv(results, file.path(OUT, "09b02_market_access_tests.csv"))

message("\n=========== reason_07 / reason_08 vs distance to market ===========")
for (s in unique(results$system)) {
  message("\n--- ", s, " ---")
  print(results %>% dplyr::filter(system == s) %>%
          dplyr::select(reason, measure, n_cited, n_not, med_cited, med_not,
                 diff_km, p, p_holm, effect) %>% as.data.frame(),
        row.names = FALSE)
}

message("
HOW TO READ THIS
  `effect` is positive when farms CITING the reason are FARTHER from town,
  i.e. when the evidence agrees with the farmer.

  THE THRESHOLD SERIES IS THE RESULT, not any single row:
    * effect turns POSITIVE as the threshold falls  -> access is real, and the
      earlier 50k-only finding was an artefact of too coarse a definition;
    * effect stays NEGATIVE at every threshold      -> the negative result is
      robust, and the reason concerns seed QUALITY or AFFORDABILITY rather than
      availability.

  `km_admseat` is the measure to trust most. It uses administrative role rather
  than the incomplete GeoNames population field, and a locality capital almost
  always has a market.

  Agreement between reason_07 and reason_08 is the validity check - they are
  the same complaint worded twice, so a measure that is picking up something
  real should treat them alike.
")
###############################################################################
