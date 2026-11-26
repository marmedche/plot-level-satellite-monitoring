###############################################################################
#                                                                             #
#  00_paths.R  -  ONE PLACE WHERE EVERY PATH IS DEFINED                       #
#                                                                             #
#  Paper 2 - Marwan Ali, University of Cologne                                #
#                                                                             #
###############################################################################
#
# WHAT THIS IS FOR
#   Every other script begins with one line:
#
#       source("00.paths.R")      # resolved by the candidate block each script carries
#
#   and then uses DATA, LANDSAT and OUT instead of writing a path out by hand.
#   Moving the project to another disk means editing ROOT below - one line, one
#   file - instead of hunting fifteen hard-coded paths.
#
# THE LAYOUT THIS ASSUMES  (updated 2026-08-19)
#   <local path>
#     00.Scripts/                     every script and notebook, plus this file
#     01.Data/
#       00.Shapes/                    Farms_starter_squares_ESS.shp, EPSG:4326
#       01.GEE_exports/               anything that came out of Earth Engine
#         01.Landsat/                 the 20 MAIN_/WFRAC_ csvs, notebook 01
#         02.iSDAsoil/                soil nutrients, texture and fcc, notebook 02
#         03.OpenLandMap/             soil carbon, notebook 03
#       02.ERA5/                      raw daily grids, 1983-2024
#       03.National/                  FAOSTAT, IFPRI, ASTI - numbered 01 to 10
#       (everything else sits FLAT directly in 01.Data)
#     02.Outputs/                     everything the pipeline writes
#     03.Docs/                        methods, references, figures
#
#   Earth Engine exports are grouped because they are the files that are NOT
#   reproducible on this machine - they cost a GEE run to replace. Everything
#   else in 01.Data is either a small external download or something a script
#   wrote, and sits flat.
#
#   Folder 03.OpenLandMap follows the numbering Marwan set
#   for 01.Landsat and 02.iSDAsoil. Rename them here if you name them differently
#   on disk - one line each, nothing else changes.
#
###############################################################################

## ===========================================================================
## ROOT IS FOUND, NOT TYPED. REWRITTEN 2026-11-01.
##
## A hardcoded ROOT was wrong for a week because the folder is 032 and the line
## said 033, and one wrong digit breaks every path in this file. So ROOT is now
## derived from where THIS FILE sits on disk: 00.paths.R lives in 00.Rscripts,
## and 00.Rscripts lives in the project root, so the root is the parent of the
## parent of this file. The project can be renamed, copied to another disk, or
## opened from a different working directory and the paths still resolve.
##
## To force a different root, set ROOT_OVERRIDE before sourcing this file:
##     ROOT_OVERRIDE <- "D:/somewhere/else"
##     source(".../00.paths.R")
## ===========================================================================

# Step 1. Find the full path of this file, however it was loaded.
.this_file <- local({
  # when sourced, the file name is on one of the calling frames
  for (i in seq_len(sys.nframe())) {
    of <- sys.frame(i)$ofile
    if (!is.null(of)) return(normalizePath(of, winslash = "/", mustWork = FALSE))
  }
  # when run with Rscript, it is on the command line
  ca <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(ca))
    return(normalizePath(sub("^--file=", "", ca[1]), winslash = "/", mustWork = FALSE))
  NA_character_                                       # pasted into the console, nothing to find
})

# Step 2. The root is the folder that CONTAINS 00.Rscripts. Walk up from this
# file, or from the working directory if the file could not be located, and stop
# at the first folder that holds both 00.Rscripts and 01.Inputs.
.find_root <- function(start) {
  p <- normalizePath(start, winslash = "/", mustWork = FALSE)
  for (i in 1:6) {                                    # six levels is more than enough
    if (dir.exists(file.path(p, "00.Rscripts")) &&
        dir.exists(file.path(p, "01.Inputs"))) return(p)
    parent <- dirname(p)
    if (identical(parent, p)) break                   # reached the drive letter
    p <- parent
  }
  NA_character_
}

ROOT <- local({
  if (exists("ROOT_OVERRIDE", inherits = TRUE))       # an explicit root always wins
    return(normalizePath(get("ROOT_OVERRIDE"), winslash = "/", mustWork = FALSE))
  r <- if (!is.na(.this_file)) .find_root(dirname(.this_file)) else NA_character_
  if (is.na(r)) r <- .find_root(getwd())              # fall back to the working directory
  if (is.na(r))
    stop("Cannot find the project root.\n",
         "  Looked up from: ", if (is.na(.this_file)) getwd() else dirname(.this_file), "\n",
         "  A root is a folder containing both 00.Rscripts and 01.Inputs.\n",
         "  Either open the project folder as the working directory, or set\n",
         "  ROOT_OVERRIDE <- \"<local path>" before sourcing this file.")
  r
})

# -------------------------------------------------------------------------
# WHERE THE SATELLITE AND CLIMATE DATA LIVE.
#
# The merged project folder holds only 01.Inputs: the survey and the
# sub-national crop statistics. The Earth Engine exports, the ERA5 grids, the
# farm shapefile and the national FAOSTAT files were never copied across, and
# they should not be, because they are large and nothing re-creates them here.
# They are still in the hydrological audit project.
#
# Found the same way rather than typed: look beside ROOT for a sibling folder
# that actually contains 01.Data/00.Shapes. Set DATA_ROOT_OVERRIDE to force it.
#
# Scripts 01 to 06, the whole perception analysis and the premise check, never
# touch this. Scripts 10 to 29 do.
# -------------------------------------------------------------------------
DATA_ROOT <- local({
  if (exists("DATA_ROOT_OVERRIDE", inherits = TRUE))
    return(normalizePath(get("DATA_ROOT_OVERRIDE"), winslash = "/", mustWork = FALSE))
  if (dir.exists(file.path(ROOT, "01.Data", "00.Shapes"))) return(ROOT)   # data is inside the project
  sibs <- list.dirs(dirname(ROOT), recursive = FALSE)                      # every folder beside the project
  hit  <- sibs[dir.exists(file.path(sibs, "01.Data", "00.Shapes"))]        # the one holding the farm shapefile
  if (length(hit)) normalizePath(hit[1], winslash = "/", mustWork = FALSE) else ROOT
})

message("ROOT      : ", ROOT)
message("DATA_ROOT : ", DATA_ROOT,
        ifelse(dir.exists(file.path(DATA_ROOT, "01.Data")), "",
               "   <- no 01.Data here. Only matters for scripts 10 to 29."))

## ===========================================================================
## EVERYTHING ELSE IS DERIVED FROM ROOT
## ===========================================================================

# Where the scripts live. Only needed if one script calls another.
# The merged project calls the folder 00.Rscripts; the old one called it
# 00.Scripts. Resolve whichever exists.
SCRIPTS <- local({
  cand <- file.path(ROOT, c("00.Rscripts", "00.Scripts"))
  hit <- cand[dir.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})

# The data folder. Earth Engine exports, ERA5, the farm shapefile and the
# national FAOSTAT files. IT SITS UNDER DATA_ROOT, NOT ROOT, because these were
# never copied into the merged project. See the note at the top of this file.
DATA <- file.path(DATA_ROOT, "01.Data")

# The farm geometry. Farms_starter_squares_ESS.shp, 1,512 polygons, EPSG:4326.
# This is the authoritative source of where a farm is - everything else that
# carries coordinates is derived from it.
#
# THE ID TRAP: the shapefile format truncates field names to 10 characters, so
# Questionnaire_ID becomes 'Questionna'. Always remap it to farm_id on read.
SHAPES <- file.path(DATA, "00.Shapes")
FARM_SHP <- file.path(SHAPES, "Farms_starter_squares_ESS.shp")

# Everything that came out of Earth Engine, grouped by the notebook that made
# it. These are the only files here that cannot be rebuilt on this machine.
GEE <- file.path(DATA, "01.GEE_exports")

# Notebook 01 - the 20 Landsat csvs, MAIN_2013 to WFRAC_2022.
LANDSAT <- file.path(GEE, "01.Landsat")

# Notebook 02 - iSDAsoil_farms.csv, iSDAsoil_fcc_farms.csv, farm_iSDAsoil.csv.
ISDA <- file.path(GEE, "02.iSDAsoil")

# Notebook 03 - OpenLandMap-soildb soil carbon, SOIL_soc.csv.
#
# 30 m, NOT 250 m. The docs said 250 m and were wrong. Settled 2026-08-18 from
# the paper itself - Hengl et al. (2026), ESSD 18:989-1036, "OpenLandMap-soildb:
# global soil information at 30 m spatial resolution for 2000-2022+", PDF in
# 4_docs/references/essd-18-989-2026.pdf - and confirmed by the exported pixel
# counts: 1.0 Landsat pixel per soil pixel, where 250 m would give 69.4.
#
# UNITS ARE IN THE COLLECTION NAME, and they are NOT the same across variables:
#   oc_iso_10694_1995_wpct   weight percent stored x100  -> divide by 10 for g/kg
#   ph_...                   pH stored x10               -> divide by 10 for pH
# Read the unit token in each name. Never assume one factor covers the family.
OLM <- file.path(GEE, "03.OpenLandMap")

# Sentinel-2 was removed from the project on 2026-08-29. Red-edge loss carried no
# signal at the crop x system x district grouping the paper uses (rho -0.025) and the
# NDRE-minus-NDVI divergence failed everywhere. Pest is Landsat only, script 12.

# The raw ERA5 daily grids, 1982-12-31 to 2024-12-31, 98 x 76 cells at 0.1 deg.
# Not from Earth Engine, so they sit in their own folder rather than under
# 01.GEE_exports. About 870 MB the pair.
ERA5 <- file.path(DATA, "02.ERA5")

# The national-scale context data - FAOSTAT, IFPRI, ASTI, GeoNames. Small
# downloads, but they carry the whole national argument for reasons 05 and 06,
# so they are numbered 01 to 10 the way the scripts are and given their own
# folder rather than being lost among the pipeline's own output files.
#
# nat("03.FAOSTAT_pesticides.csv") is the shorthand; see 00.README.md in the
# folder for what each file is and the two naming errors that were fixed.
#
# THE HERBICIDE TRAP, and it is the one that matters most here: file 03 carries
# BOTH a `Herbicides` total row AND eleven herbicide sub-items. Matching on the
# word "Herbicide" sums both and DOUBLES the answer - 8,153 t for 2018 against a
# true 4,077 t. Always filter Item == "Herbicides" exactly.
NATIONAL <- file.path(DATA, "03.National")

# The numbered national files, so a script names the variable rather than the
# download date FAOSTAT happened to stamp on the file.
FAO_NUTRIENT   <- file.path(NATIONAL, "01.FAOSTAT_nutrient_budget.csv")   # N/P/K
FAO_CROPS      <- file.path(NATIONAL, "02.FAOSTAT_crops_production.csv")  # area, yield
FAO_PESTICIDES <- file.path(NATIONAL, "03.FAOSTAT_pesticides.csv")        # herbicides
FAO_FERTILIZER <- file.path(NATIONAL, "04.FAOSTAT_fertilizers.csv")       # by nutrient

# The three IFPRI Social Accounting Matrices, read by script 06b for the two
# socioeconomic reasons that have no biophysical indicator - unavailable
# agricultural inputs (reason_11) and shortage of labour (reason_10).
# THE THREE ARE NOT THE SAME MATRIX, and the difference decides what may be
# claimed from them. 2012 has 70 activities and splits every crop by farming
# system (aSrg_irg, aSrg_mr, aSrg_trf), so it is the ONLY vintage that can be
# crossed with this study's three systems. 2019 and 2021 have 41 activities and
# NO system split: sorghum, millet and wheat share one "other cereals" column.
# The land factor is also accounted differently - 1 to 4 per cent of crop cost
# in 2012 against 25 per cent in 2019 and 2021 - so a share from one vintage is
# a share of a different denominator from the next and the three levels must
# never be placed side by side as a series.
IFPRI_SAM_2012 <- file.path(NATIONAL, "11.IFPRI_SAM_2012.xls")    # system split
IFPRI_SAM_2019 <- file.path(NATIONAL, "05.IFPRI_SAM_2019.csv")    # national only
IFPRI_SAM_2021 <- file.path(NATIONAL, "06.IFPRI_SAM_2021.csv")    # national only

# Everything the pipeline writes. Separate from 01.Data so that a re-run can be
# wiped without touching the inputs.
OUT <- file.path(ROOT, "02.Outputs")

# Objective 1 - the audit - writes into its own subfolder, so Objectives 2 and 3
# can later sit beside it without their outputs mixing. Scripts call this as
#   o("1301_farm_year_indicator.csv")
# and AUDIT is provided for anywhere that needs the folder itself.
# CHANGED 2026-08-29. Outputs are now NUMBERED by the script that writes them
# (05_, 06_, 07_ ...), so they no longer need a subfolder to keep them apart.
# Everything Objective 1 writes goes straight into 02.Outputs.
AUDIT <- OUT

# Methods, references and figures. Nothing reads from here; it is listed so the
# scripts can point you at it in a message.
DOCS <- local({
  cand <- file.path(ROOT, c("03.Lit", "03.Docs", "4_docs"))                # merged, old, older
  hit <- cand[dir.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})

# Every figure and map the paper uses. A TOP-LEVEL folder, not under 02.Outputs,
# because these are deliverables rather than intermediate results - they go
# straight into the manuscript and are the things a co-author asks for.
# The merged project calls it "04. Maps and Figures". Resolve whichever exists
# rather than creating an empty second folder beside it.
FIGS <- local({
  cand <- file.path(ROOT, c("04. Maps and Figures", "03.Figures and maps", "03.Figures"))
  hit <- cand[dir.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})
dir.create(FIGS, showWarnings = FALSE, recursive = TRUE)

# Create the output folders if this is a first run. Data folders are NOT created
# automatically - if 01.Data is missing that is a real problem and should stop
# the run rather than be papered over with an empty directory.
dir.create(OUT,   showWarnings = FALSE, recursive = TRUE)
dir.create(AUDIT, showWarnings = FALSE, recursive = TRUE)

## ===========================================================================
## TWO SHORTHANDS, SO SCRIPTS STAY READABLE
## ===========================================================================

# d("0106_survey_all_compact.csv")   ->  01.Data/0106_survey_all_compact.csv
d <- function(...) file.path(DATA, ...)

# o("1301_farm_year_indicator.csv")  ->  02.Outputs/1301_farm_year_indicator.csv
#
# Objective 1 writes straight into 02.Outputs, numbered by script. Pass the file
# NAME only - OUT already ends in 02.Outputs.
#
# DEFENSIVE, ADDED 2026-08-30. Older versions of these scripts wrote
# o("02.Outputs/1301_farm_year_indicator.csv"), which resolved to
# 02.Outputs/02.Outputs/... and stopped the run. Every script in this folder has
# been corrected, but a stale copy of one script mixed in with new ones caused
# that failure three times in one morning. o() now strips a leading
# "02.Outputs/" if it finds one, so an old and a new script both resolve to the
# same, correct place. The "../03.Results/..." form is untouched, because the
# pattern is anchored at the start of the string.
o <- function(...) {
  parts <- c(...)
  parts[1] <- sub("^02[.]Outputs[/\\\\]", "", parts[1])
  file.path(OUT, parts)
}

# l("MAIN_2018.csv")            ->  01.Data/01.GEE_exports/01.Landsat/MAIN_2018.csv
l <- function(...) file.path(LANDSAT, ...)

# g("02.iSDAsoil", "farm_iSDAsoil.csv") -> 01.Data/01.GEE_exports/02.iSDAsoil/...
# Use this for the soil exports, or the named shorthands below.
g <- function(...) file.path(GEE, ...)

# nat("03.FAOSTAT_pesticides.csv") -> 01.Data/03.National/03.FAOSTAT_pesticides.csv
#
# CALLED nat(), NOT n(). THIS IS NOT A STYLE CHOICE - READ BEFORE RENAMING IT.
# An earlier version of this file defined n() here. `n` is dplyr's row-count
# function, so every n() in every script that sources this file resolved to the
# path helper instead of to the row count. It failed SILENTLY and wrote the
# literal string "<local path>" into
# three count columns of farm_year_indicator.csv, and it turned
# `filter(n() >= 6)` into a string comparison that passes every row, because
# "E:/Phd..." >= "6" is TRUE in ASCII.
#
# Never define a function here whose name collides with a dplyr verb or helper:
# n, count, filter, select, first, last, lag, lead, between, desc.
nat <- function(...) file.path(NATIONAL, ...)

## ===========================================================================
## THE MANIFEST - WHAT MUST BE COPIED IN BEFORE ANYTHING WILL RUN
## ===========================================================================
#
# These are INPUTS. Nothing in the pipeline produces them; they come from Earth
# Engine, from FAOSTAT, or from the survey. Everything else in 01.Data is
# written by a script and will reappear on a re-run.

# Flat in 01.Data. Small external downloads and the survey.
REQUIRED_INPUTS <- c(
  "0106_survey_all_compact.csv",        # 1,512 farmers, the 23 reasons, crops, dates
  "farm_pixel_count.csv",          # farm pixel counts, the farm-size control
  "farm_market_access.csv"         # travel time and distance to towns; farm-level
)

# In their own folders, because they are not Earth Engine exports.
REQUIRED_OTHER <- list(
  "00.Shapes"   = c("Farms_starter_squares_ESS.shp",   # the geometry
                    "Farms_starter_squares_ESS.dbf",   # attributes, incl. Questionna
                    "Farms_starter_squares_ESS.shx",   # the index
                    "Farms_starter_squares_ESS.prj"),  # the CRS - EPSG:4326
  "02.ERA5"     = c("tmax_C.nc",                       # daily maximum temperature
                    "wind_speed_mean_ms.nc"),          # daily mean wind speed

  # The national context. The first four are read by scripts 18 and 21. The three
  # IFPRI matrices, 05, 06 and 11, are read by script 06b. The rest are kept for
  # the discussion and for the market-access layer's provenance, so they are
  # listed as optional further down rather than blocking a run.
  "03.National" = c("01.FAOSTAT_nutrient_budget.csv",  # reason 05, N/P/K balance
                    "02.FAOSTAT_crops_production.csv", # area, production, yield
                    "03.FAOSTAT_pesticides.csv",       # reason 06, herbicides
                    "04.FAOSTAT_fertilizers.csv")      # reason 05, by nutrient
)

# Optional. The scripts that use these skip them cleanly if they are absent.
OPTIONAL_INPUTS <- c(
  "FAOSTAT_seed_use.csv",          # never downloaded; not available for Sudan
  "farm_year_SWDI_smap.csv"        # the SMAP cross-check for the water result
)

# Optional national files. The three IFPRI matrices ARE computed on, by script
# 06b; they stay in this list only because the audit chain runs without them.
OPTIONAL_OTHER <- list(
  "03.National" = c("05.IFPRI_SAM_2019.csv",        # script 06b, national only
                    "06.IFPRI_SAM_2021.csv",        # script 06b, national only
                    "07.IFPRI_population_2019.csv",
                    "08.IFPRI_population_2021.csv",
                    "09.ASTI_research_spending.xls", # agricultural research
                    "10.GeoNames_SD.txt",            # gazetteer behind the towns
                    "11.IFPRI_SAM_2012.xls",         # script 06b, by farming system
                    "12.IFPRI_SAM_2012_readme.txt")  # its account list and citation
)

# The Earth Engine exports, each in its own subfolder of 01.GEE_exports.
# Named as folder = files, so check_inputs() can look in the right place.
REQUIRED_GEE <- list(
  # CALENDAR years, not season-years. 2023 is required: a winter season sown in
  # November 2022 is season_year 2022 but is harvested in March 2023, so its data
  # lives in the 2023 file. Without it winter 2022 cannot be built at all.
  "01.Landsat"     = c(sprintf("MAIN_%d.csv",  2013:2023),
                       sprintf("WFRAC_%d.csv", 2013:2023)),
  "02.iSDAsoil"    = c("farm_iSDAsoil.csv",        # nutrients and texture
                       "iSDAsoil_fcc_farms.csv"),  # fertility class; id col
                                                   # see ALTERNATIVES below -
                                                   # iSDAsoil_farms.csv also works
                                                   # 'Questionna', value 'mode'
  "03.OpenLandMap" = c("SOIL_soc.csv")      # soil carbon, 30 m
)

# Sentinel-2 raw bands, the Striga flowering route. Null result, not used.
# Optional: nothing breaks without it, and it is a new line of enquiry rather
# than part of the settled pipeline.
STRIGA <- file.path(GEE, "05.Striga")
OPTIONAL_GEE <- list(
  "05.Striga" = sprintf("S2_striga_%d.csv", 2019:2022)
)


## ---------------------------------------------------------------------------
## ACCEPTED ALTERNATIVE FILENAMES
## ---------------------------------------------------------------------------
# The same file arrives under two names depending on how far it was processed
# before it landed on disk, and the scripts already handle both. Without this
# list check_inputs() raises a false alarm on a file that is actually present.
#
#   iSDAsoil_farms.csv   the raw Google Drive download from notebook 02. Its id
#                        column is the truncated shapefile name 'Questionna'.
#   farm_iSDAsoil.csv    the same table after notebook 02 Cell 4 remaps that
#                        column to farm_id. Nothing else differs - the values
#                        are identical (nitrogen 0.773 g/kg, pH 7.676 in both).
#
# Script 10 tries both filenames and remaps the id either way, so either copy
# runs. Verified 2026-08-22.
ALTERNATIVES <- list(
  "farm_iSDAsoil.csv" = "iSDAsoil_farms.csv"
)

check_inputs <- function(verbose = TRUE) {
  # Report which inputs are present before a run, so a missing file is found in
  # one second rather than forty minutes into script 09.

  # Build one table of every expected file, where it should be, and whether it
  # is required or can be skipped.
  want <- rbind(
    data.frame(file = REQUIRED_INPUTS, where = DATA, need = "required"),
    data.frame(file = OPTIONAL_INPUTS, where = DATA, need = "optional")
  )

  # Add the Earth Engine exports, each with its own subfolder as `where`.
  for (folder in names(REQUIRED_GEE))
    want <- rbind(want,
                  data.frame(file  = REQUIRED_GEE[[folder]],
                             where = file.path(GEE, folder),
                             need  = "required"))

  # Add the shapefile and the ERA5 grids, which sit directly under 01.Data.
  for (folder in names(REQUIRED_OTHER))
    want <- rbind(want,
                  data.frame(file  = REQUIRED_OTHER[[folder]],
                             where = file.path(DATA, folder),
                             need  = "required"))

  # Optional Earth Engine exports - new lines of enquiry, nothing depends on them.
  for (folder in names(OPTIONAL_GEE))
    want <- rbind(want,
                  data.frame(file  = OPTIONAL_GEE[[folder]],
                             where = file.path(GEE, folder),
                             need  = "optional"))

  # Optional files in the non-GEE folders - the IFPRI, ASTI and GeoNames context.
  for (folder in names(OPTIONAL_OTHER))
    want <- rbind(want,
                  data.frame(file  = OPTIONAL_OTHER[[folder]],
                             where = file.path(DATA, folder),
                             need  = "optional"))

  # Test each one on disk.
  want$found <- file.exists(file.path(want$where, want$file))

  # Second chance for anything with an accepted alternative name. Only files
  # still missing are re-tested, and the name actually found is written back so
  # the report shows what is on disk rather than what was asked for.
  for (i in which(!want$found & want$file %in% names(ALTERNATIVES))) {
    alt <- ALTERNATIVES[[want$file[i]]]
    if (file.exists(file.path(want$where[i], alt))) {
      want$found[i] <- TRUE
      want$file[i]  <- alt
    }
  }

  # Size in MB, so an accidentally truncated copy is visible too.
  want$MB <- ifelse(want$found,
                    round(file.size(file.path(want$where, want$file)) / 1e6, 1),
                    NA)

  if (verbose) {
    message("ROOT : ", ROOT)
    message("DATA : ", DATA)
    message("GEE  : ", GEE)
    message("ERA5 : ", ERA5)
    message("NATL : ", NATIONAL)
    message("SHP  : ", FARM_SHP)
    message("OUT  : ", OUT, "\n")

    # Print only what is wrong, plus a one-line summary. A wall of OK lines
    # trains you to stop reading it.
    bad <- want[!want$found & want$need == "required", ]
    if (nrow(bad) == 0) {
      message("all ", sum(want$need == "required"), " required inputs present")
    } else {
      message("MISSING ", nrow(bad), " required input(s):")
      for (i in seq_len(nrow(bad)))
        message("   ", bad$file[i], "   -> should be in ", bad$where[i])
    }

    skip <- want[!want$found & want$need == "optional", ]
    if (nrow(skip) > 0)
      message("optional, will be skipped: ", paste(skip$file, collapse = ", "))
  }

  # Returned invisibly so a script can test it without printing twice.
  invisible(want)
}

## ===========================================================================
## GUARD - THIS FILE MUST NOT MASK A dplyr VERB
## ===========================================================================
# Sourcing this file puts every name it defines into the global environment,
# where it can shadow a function the scripts rely on. That already happened once
# and cost a full re-run: a helper called n() shadowed dplyr's row-count n(), so
# count columns were written as a file path and `filter(n() >= 6)` silently
# passed every row.
#
# The check runs on every source() so the mistake cannot come back quietly.
local({
  reserved <- c("n", "count", "filter", "select", "mutate", "arrange", "rename",
                "first", "last", "lag", "lead", "between", "desc", "across",
                "group_by", "summarise", "summarize", "slice", "pull", "case_when")
  clash <- intersect(reserved, ls(envir = globalenv()))
  # only complain about things THIS file defined - a function, not a data object
  clash <- clash[vapply(clash, function(x) is.function(get(x, envir = globalenv())),
                        logical(1))]
  if (length(clash) > 0)
    stop("00_paths.R defines ", paste(clash, collapse = ", "),
         ", which shadows a dplyr function of the same name.\n",
         "  Rename the helper. See the note above nat().")
})

message("paths loaded from 00_paths.R  |  ROOT = ", ROOT)


###############################################################################
#  ADDED 2026-10-30 FOR THE MERGED PAPER
#
#  The merged project uses 00.Rscripts / 01.Inputs / 02.Outputs, while the
#  existing E project uses 00.Scripts / 01.Data / 02.Outputs. The block below
#  resolves both, so the five new scripts (01 to 06) and the twenty copied ones
#  can share one paths file.
###############################################################################

# pick whichever of a set of candidate folders actually exists
.pick <- function(...) {
  cand <- file.path(ROOT, c(...))
  hit  <- cand[dir.exists(cand)]
  if (length(hit)) hit[1] else cand[1]          # fall back to the first name
}

# INPUTS: where the survey and the sub-national statistics live
INPUTS  <- .pick("01.Inputs", "01.Data")

# OUTPUTS: where every script writes. Same name in both layouts.
OUTPUTS <- file.path(ROOT, "02.Outputs")
dir.create(OUTPUTS, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# THE SIX INPUT SUBFOLDERS, ordered by the flow of the paper. Added 2026-11-01.
# Input 1.n feeds output 2.n, and the numbering matches the script numbers.
# See 01.Inputs/README_input_structure.md.
#
# Every one of these falls back to INPUTS itself if the subfolder does not
# exist, so the paths resolve both before and after the files are sorted and
# the project is never in a half-moved state that stops a run.
# ---------------------------------------------------------------------------
.inp <- function(sub) {                            # the subfolder, or INPUTS if it is not there
  p <- file.path(INPUTS, sub)
  if (dir.exists(p)) p else INPUTS
}

IN_SURVEY      <- .inp("1.1 Survey")                        # scripts 01 to 05
IN_SUBNATIONAL <- .inp("1.2 Sub-national crop statistics")  # script 06, the premise check
IN_GEOMETRY    <- .inp("1.3 Farm geometry")                 # the farm polygons
IN_SATELLITE   <- .inp("1.4 Satellite")                     # scripts 07 to 09 exports
IN_CLIMATE     <- .inp("1.5 Climate")                       # script 10, ERA5
IN_NATIONAL    <- .inp("1.6 National context")              # FAOSTAT, scripts 18 and 21

# ---------------------------------------------------------------------------
# THE SURVEY, in both the raw and the compact form.
# Searched in the new subfolder first, then the old flat locations, so this
# works whether or not build_input_folders.ps1 has been run.
# ---------------------------------------------------------------------------
SURVEYS_RAW    <- local({
  cand <- c(file.path(IN_SURVEY, "Surveys_raw.csv"),                    # 1.1 Survey, the new home
            file.path(INPUTS, "1.1 Survey", "Surveys_raw.csv"),         # same, if IN_SURVEY fell back
            file.path(INPUTS, "Surveys_raw.csv"),                       # flat in 01.Inputs, the old home
            file.path(ROOT, "01.Inputs", "Surveys_raw.csv"),
            file.path(ROOT, "01.Data", "Surveys_raw.csv"))
  hit <- cand[file.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})
SURVEY_COMPACT <- local({
  cand <- c(file.path(OUTPUTS, "2.1 Sample and perceived decline", "0106_survey_all_compact.csv"), # script 01 writes it here
            file.path(IN_SURVEY, "0106_survey_all_compact.csv"),
            file.path(INPUTS, "0106_survey_all_compact.csv"),
            file.path(OUTPUTS, "0106_survey_all_compact.csv"))
  hit <- cand[file.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})

# the sub-national crop statistics, the workbook plus the five CSVs
SUBNATIONAL <- local({
  cand <- c(IN_SUBNATIONAL,                                             # 1.2, the new home
            file.path(INPUTS, "1.2 Sub-national crop statistics"),
            file.path(INPUTS, "subnational_crop_statistics"),           # the old flat folder
            file.path(ROOT, "01.Data", "subnational_crop_statistics"))
  hit <- cand[dir.exists(cand)]; if (length(hit)) hit[1] else cand[1]
})

# ---------------------------------------------------------------------------
# THE SEVEN RAW SURVEY MODULES.
#
# Only script 01 reads these, and only to write Surveys_raw.csv. They live in
# the SHADRESS data collection, outside this project, so this is the ONE path in
# the whole file that cannot be derived from ROOT.
#
# To point it elsewhere, set the override before sourcing this file:
#     SURVEY_MODULES_OVERRIDE <- "E:/<wherever the seven CSVs are>"
#
# A wrong value here blocks script 01 and nothing else, because Surveys_raw.csv
# is already in 01.Inputs.
# ---------------------------------------------------------------------------
SURVEY_MODULES <- local({
  if (exists("SURVEY_MODULES_OVERRIDE", inherits = TRUE))
    return(normalizePath(get("SURVEY_MODULES_OVERRIDE"), winslash = "/", mustWork = FALSE))
  cand <- c(
    file.path(IN_SURVEY, "survey_modules"),                    # 1.1 Survey/survey_modules, the new home
    file.path(INPUTS, "1.1 Survey", "survey_modules"),         # same, if IN_SURVEY fell back to INPUTS
    file.path(INPUTS, "survey_modules"),                       # a flat copy in 01.Inputs
    "<local path>"       # the original location on the E disk
  )
  hit <- cand[dir.exists(cand)]                                # keep whichever exists
  if (length(hit)) hit[1] else cand[1]                         # else return the first, so the message shows it
})

# the seven file names script 01 expects, in merge order
SURVEY_MODULE_FILES <- c(
  "01_General_information.csv",          # module 01
  "02_Household Characteristics.csv",    # module 02
  "03_Agricultrual_Sector.csv",          # module 03, the typo is in the file name
  "04_crop_productivity.csv",            # module 04
  "05_Climate_change_perception.csv",    # module 05
  "06_Seasonal_climate_forecast.csv",    # module 06
  "07_Adaptation_measures.csv"           # module 07
)

# the figure folder, under either name
FIGURES <- .pick("04. Maps and Figures", "03.Figures and maps", "03.Figures")

# the five output subfolders the merged paper writes to, created on demand
OUT_A1 <- file.path(OUTPUTS, "2.1 Sample and perceived decline")
OUT_B  <- file.path(OUTPUTS, "2.2 Dominance of cited reasons")
OUT_C  <- file.path(OUTPUTS, "2.3 Reasons by system and moderation")
OUT_D1 <- file.path(OUTPUTS, "2.4 Premise check sub-national yield")
OUT_D2 <- file.path(OUTPUTS, "2.5 The audit and the prediction test")
# NOT `for (d in ...)`. This file defines d() as the data-folder shorthand near
# the top, and a loop variable called d overwrites it with a character string,
# so every later d("file.csv") fails with "attempt to apply non-function".
# Same class of bug as the nat() note above. Found and fixed 2026-11-01.
for (.outdir in c(OUT_A1, OUT_B, OUT_C, OUT_D1, OUT_D2))
  dir.create(.outdir, recursive = TRUE, showWarnings = FALSE)
rm(.outdir)

# ---------------------------------------------------------------------------
# THE AUDIT WRITES INTO 2.5, NOT LOOSE INTO 02.Outputs. Added 2026-11-06.
#
# OUT was set near the top of this file to ROOT/02.Outputs, and the audit
# scripts 10 to 24 write through o(), which is file.path(OUT, ...). So every
# audit file would have landed loose in 02.Outputs, beside the five numbered
# folders, and 2.5 would have stayed empty however many times the chain ran.
# Point OUT at 2.5 so o("1501_farm_level_shift.csv") resolves inside it.
#
# This is safe for scripts 01 to 06 and 26 to 30. Each of them sets its own
# OUT immediately after sourcing this file, to the section folder it belongs
# to, so the value here is overwritten before anything is written. Scripts 10
# to 24 never set OUT and are the only ones that use o().
#
# AUDIT follows OUT, because it was defined as a copy of it.
# ---------------------------------------------------------------------------
OUT   <- OUT_D2
AUDIT <- OUT_D2

###############################################################################
# IF THE SATELLITE AND CLIMATE DATA HAVE BEEN MOVED INTO 01.Inputs, USE THEM
# FROM THERE. Added 2026-11-01.
#
# SHAPES, LANDSAT, ISDA, ERA5 and NATIONAL were defined near the top of this
# file from DATA, which lives in the hydrological audit project. If a copy now
# sits in the numbered input folders, that copy wins. If not, nothing changes
# and scripts 10 to 29 keep reading the old project. Either layout works.
#
# The test is a FILE, not just the folder, because build_input_folders.ps1
# creates the folders before anything is copied into them.
###############################################################################

if (file.exists(file.path(IN_GEOMETRY, "Farms_starter_squares_ESS.shp"))) {
  SHAPES   <- IN_GEOMETRY                                        # 1.3 Farm geometry
  FARM_SHP <- file.path(SHAPES, "Farms_starter_squares_ESS.shp") # the 1,512 polygons
}

if (length(Sys.glob(file.path(IN_SATELLITE, "Landsat", "MAIN_*.csv"))))
  LANDSAT <- file.path(IN_SATELLITE, "Landsat")                  # 1.4 Satellite/Landsat

if (length(Sys.glob(file.path(IN_SATELLITE, "iSDAsoil", "*.csv"))))
  ISDA <- file.path(IN_SATELLITE, "iSDAsoil")                    # 1.4 Satellite/iSDAsoil

if (length(Sys.glob(file.path(IN_CLIMATE, "ERA5", "*"))))
  ERA5 <- file.path(IN_CLIMATE, "ERA5")                          # 1.5 Climate/ERA5

if (file.exists(file.path(IN_NATIONAL, "01.FAOSTAT_nutrient_budget.csv"))) {
  NATIONAL       <- IN_NATIONAL                                  # 1.6 National context
  FAO_NUTRIENT   <- file.path(NATIONAL, "01.FAOSTAT_nutrient_budget.csv")
  FAO_CROPS      <- file.path(NATIONAL, "02.FAOSTAT_crops_production.csv")
  FAO_PESTICIDES <- file.path(NATIONAL, "03.FAOSTAT_pesticides.csv")
  FAO_FERTILIZER <- file.path(NATIONAL, "04.FAOSTAT_fertilizers.csv")
  # The three IFPRI matrices move with NATIONAL. This line was missing when the
  # variables were first added on 2026-11-07, so they kept pointing at
  # 01.Data/03.National while every FAOSTAT file had moved to 1.6 National
  # context. Script 06b would have read the wrong folder.
  IFPRI_SAM_2012 <- file.path(NATIONAL, "11.IFPRI_SAM_2012.xls")
  IFPRI_SAM_2019 <- file.path(NATIONAL, "05.IFPRI_SAM_2019.csv")
  IFPRI_SAM_2021 <- file.path(NATIONAL, "06.IFPRI_SAM_2021.csv")
}

# ---------------------------------------------------------------------------
# FARM_GEO - THE ONE FILE THAT CARRIES District, State AND system.
# Added 2026-11-06, and it replaces five separate search lists.
#
# District is not in the Landsat series and not in the survey. It is a
# shapefile attribute that travels with the Earth Engine exports, in
# farm_pixel_count.csv, 1,512 rows. Scripts 16, 17, 18, 20 and 21 each looked
# for it in their own way: three of them read d("farm_pixel_count.csv"), which
# resolves into the OLD audit project, and the other two carried a candidate
# list that did not include the merged input folder at all. On a clean merged
# tree script 16 would have stopped with "No file carrying District found".
#
# One resolved path here, searched in order: the merged input folder first,
# then the old GEE export folder, then the flat data folder, then the ledger,
# which carries District but is written late in the chain.
# ---------------------------------------------------------------------------
FARM_GEO <- local({
  cand <- c(file.path(LANDSAT, "farm_pixel_count.csv"),        # 1.4 Satellite/Landsat
            file.path(IN_SATELLITE, "farm_pixel_count.csv"),   # loose in 1.4
            file.path(GEE, "01.Landsat", "farm_pixel_count.csv"),
            file.path(DATA, "farm_pixel_count.csv"),           # the old flat home
            file.path(OUT, "2105_LEDGER_objective_1.csv"))     # last resort
  hit <- cand[file.exists(cand)]
  if (length(hit)) hit[1] else cand[1]        # return the first name, so the message shows it
})
message("FARM_GEO    : ", FARM_GEO,
        ifelse(file.exists(FARM_GEO), "", "   <- MISSING, scripts 16 to 21 need District"))

# ---------------------------------------------------------------------------
# THE OTHER THREE EXTRACTED FILES, resolved once for the same reason.
# Added 2026-11-06, alongside FARM_GEO.
#
# Scripts 18 and 21 searched for these with g("02.iSDAsoil", ...) and
# d("farm_market_access.csv"), both of which resolve into the OLD audit
# project. ISDA is repointed above to 1.4 Satellite/iSDAsoil when a copy is
# there, but the candidate lists never consulted it. Each of the three below
# searches the merged input folder first and the old tree afterwards, so a
# clean merged checkout runs without the old project being present.
#
# SOIL_ISDA  the 1,512-row iSDAsoil extract: P, K, N, carbon, pH, texture
# SOIL_FCC   the fertility capability classification, class 256 = calcareous
# MARKET_ACC distance to the nearest settlement, the seed indicator
# ---------------------------------------------------------------------------
.first_file <- function(cand) {               # the first candidate that exists
  hit <- cand[file.exists(cand)]
  if (length(hit)) hit[1] else cand[1]        # else the first name, so messages show it
}

SOIL_ISDA <- .first_file(c(
  file.path(ISDA, "farm_iSDAsoil.csv"),                 # 1.4 Satellite/iSDAsoil
  file.path(ISDA, "iSDAsoil_farms.csv"),                # the same file, older name
  file.path(GEE, "02.iSDAsoil", "farm_iSDAsoil.csv"),   # the old GEE export folder
  file.path(GEE, "02.iSDAsoil", "iSDAsoil_farms.csv"),
  file.path(DATA, "farm_iSDAsoil.csv")))                # the old flat home

SOIL_FCC <- .first_file(c(
  file.path(ISDA, "iSDAsoil_fcc_farms.csv"),
  file.path(GEE, "02.iSDAsoil", "iSDAsoil_fcc_farms.csv"),
  file.path(DATA, "iSDAsoil_fcc_farms.csv")))

# MARKET_ACC is an OUTPUT of 09b, so 02.Outputs/2.5 comes first. The older
# locations are kept as fallbacks so a tree that has not been re-run still works.
# Corrected 2026-11-06: it used to search the INPUT folder first, which is where
# 09b wrongly wrote it. Inputs in 01.Inputs, outputs in 02.Outputs, no exceptions.
MARKET_ACC <- .first_file(c(
  file.path(OUT_D2, "09b01_farm_market_access.csv"),            # 09b writes it here
  file.path(IN_SATELLITE, "market_access", "farm_market_access.csv"),
  file.path(IN_SATELLITE, "farm_market_access.csv"),
  file.path(GEE, "04.MarketAccess", "farm_market_access.csv"),
  file.path(DATA, "farm_market_access.csv")))

message("SOIL_ISDA   : ", SOIL_ISDA,  ifelse(file.exists(SOIL_ISDA),  "", "   <- MISSING"))
message("SOIL_FCC    : ", SOIL_FCC,   ifelse(file.exists(SOIL_FCC),   "", "   <- MISSING"))
message("MARKET_ACC  : ", MARKET_ACC, ifelse(file.exists(MARKET_ACC), "", "   <- MISSING"))

# report what was resolved, so a wrong path fails loudly at the top of a run
message("INPUTS      : ", INPUTS,      ifelse(dir.exists(INPUTS), "", "   <- MISSING"))
message("OUTPUTS     : ", OUTPUTS)
message("SURVEYS_RAW : ", SURVEYS_RAW, ifelse(file.exists(SURVEYS_RAW), "", "   <- MISSING"))
message("SURVEY_MODULES: ", SURVEY_MODULES,
        ifelse(dir.exists(SURVEY_MODULES), "", "   <- MISSING, script 01 cannot run"))
message("SUBNATIONAL : ", SUBNATIONAL, ifelse(dir.exists(SUBNATIONAL), "", "   <- MISSING"))

# the six numbered input folders, and whether each resolved or fell back
message("\n01.Inputs, by the flow of the paper:")
for (.p in list(c("1.1 Survey",                       IN_SURVEY),
                c("1.2 Sub-national crop statistics", IN_SUBNATIONAL),
                c("1.3 Farm geometry",                IN_GEOMETRY),
                c("1.4 Satellite",                    IN_SATELLITE),
                c("1.5 Climate",                      IN_CLIMATE),
                c("1.6 National context",             IN_NATIONAL)))
  message(sprintf("  %-34s %s", .p[1],
                  if (identical(.p[2], INPUTS)) "not created yet, using 01.Inputs itself"
                  else sprintf("%d file(s)", length(list.files(.p[2], recursive = TRUE)))))
rm(.p)

# where the audit will read its big inputs from, old project or new input folder
message("\nAudit inputs, scripts 10 to 29:")
message("  FARM_SHP  : ", FARM_SHP, ifelse(file.exists(FARM_SHP), "", "   <- MISSING"))
message("  LANDSAT   : ", LANDSAT,  ifelse(dir.exists(LANDSAT),   "", "   <- MISSING"))
message("  ERA5      : ", ERA5,     ifelse(dir.exists(ERA5),      "", "   <- MISSING"))
message("  NATIONAL  : ", NATIONAL, ifelse(dir.exists(NATIONAL),  "", "   <- MISSING"))
