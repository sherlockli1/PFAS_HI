# ======================================================================
# PFAS MANUSCRIPT PIPELINE v5.3 (REVISED)
# ======================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(tidyr)
  library(purrr)
  library(ggplot2)
  library(sf)
  library(rnaturalearth)
  library(patchwork)
  library(readxl)
  library(janitor)
})

# -------------------------
# 0) Paths + output folders
# -------------------------
PATH_BWS <- "BWS_data.csv"

PATH_EPA_DW       <- "EPA_drinking_water.xlsx"
PATH_EPA_FED      <- "EPA_federal_site.xlsx"
PATH_EPA_IND      <- "EPA_industrial_sectors.xlsx"
PATH_EPA_SPILL    <- "EPA_spill.xlsx"
PATH_EPA_SUPERFND <- "EPA_superfund_site.xlsx"
PATH_EPA_TRANS    <- "EPA_transfer.xlsx"

PATH_HI_DW_XLSX   <- "Hawaii_PFAS_Drinking_Water.xlsx"
PATH_HI_WW_XLSX   <- "Hawaii_PFAS_WWTP_Landfill_AFFF.xlsx"
PATH_HI_GW_XLSX   <- "Hawaii_PFAS_Groundwater.xlsx"

# -------------------------
# Military add-ons
# -------------------------
PATH_MIL_PASI_XLSX <- "PFAS_extracted_data_with_geocoding.xlsx"  # has All_Results_Long + All_Risk_Levels + Geocode_Links
PATH_JBPHH_LOC_XLSX <- "Location JBPHH.xlsx"
PATH_JBPHH_GW_XLSX  <- "PFAS GroundWater JBPHH.xlsx"

END_DATE <- as.Date("2025-12-31")

OUT_DIR <- "pfas_outputs_V53_all_excel"
DIR_MAIN_T <- file.path(OUT_DIR, "main_tables")
DIR_MAIN_F <- file.path(OUT_DIR, "main_figures")
DIR_SUP_T  <- file.path(OUT_DIR, "supp_tables")
DIR_SUP_F  <- file.path(OUT_DIR, "supp_figures")
DIR_QC     <- file.path(OUT_DIR, "qc")
DIR_GEO    <- file.path(OUT_DIR, "geo")

dir.create(DIR_MAIN_T, showWarnings=FALSE, recursive=TRUE)
dir.create(DIR_MAIN_F, showWarnings=FALSE, recursive=TRUE)
dir.create(DIR_SUP_T,  showWarnings=FALSE, recursive=TRUE)
dir.create(DIR_SUP_F,  showWarnings=FALSE, recursive=TRUE)
dir.create(DIR_QC,     showWarnings=FALSE, recursive=TRUE)
dir.create(DIR_GEO,    showWarnings=FALSE, recursive=TRUE)

stopifnot(
  file.exists(PATH_BWS),
  file.exists(PATH_EPA_DW),
  file.exists(PATH_EPA_FED),
  file.exists(PATH_EPA_IND),
  file.exists(PATH_EPA_SPILL),
  file.exists(PATH_EPA_SUPERFND),
  file.exists(PATH_EPA_TRANS),
  file.exists(PATH_HI_DW_XLSX),
  file.exists(PATH_HI_WW_XLSX),
  file.exists(PATH_HI_GW_XLSX),
  file.exists(PATH_MIL_PASI_XLSX),
  file.exists(PATH_JBPHH_LOC_XLSX),
  file.exists(PATH_JBPHH_GW_XLSX)
)

# -------------------------
# 1) Tunables
# -------------------------
# Centroid handling is OPTIONAL. If you want to keep centroids in Table/Figure outputs, set FALSE.
DROP_CENTROIDS_MAIN <- FALSE

# Figure 1 settings
N_PFAS_FIG1 <- 6
SHOW_WELL_LEGEND_FIG1 <- TRUE

# Hawaiʻi bbox for QC (EPA points)
HI_BBOX <- list(ymin=18.5, ymax=22.6, xmin=-161.5, xmax=-154.5)

# -------------------------
# 2) Benchmarks + labels
# -------------------------
BENCH <- tibble::tribble(
  ~pfas,  ~benchmark_value, ~benchmark_unit, ~benchmark_type,
  "PFOA", 4,                "ng/L",          "MCL",
  "PFOS", 4,                "ng/L",          "MCL",
  "HI",   1.0,              "HI",            "Hazard Index threshold"
)

PFAS_LABEL <- c("PFHXS"="PFHxS", "PFHXA"="PFHxA", "PFHPA"="PFHpA", "PFPEA"="PFPeA")

# -------------------------
# 3) Helpers
# -------------------------
trim_upper <- function(x) toupper(str_trim(as.character(x)))

parse_bool <- function(x) {
  if (is.logical(x)) return(dplyr::coalesce(x, FALSE))
  if (is.numeric(x)) return(dplyr::coalesce(x, 0) != 0)
  s <- tolower(str_trim(as.character(x))); s[is.na(s)] <- ""
  s %in% c("true","t","yes","y","1","detected","at or above")
}

extract_num <- function(x) {
  x <- as.character(x)
  out <- stringr::str_extract(x, "[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?")
  suppressWarnings(as.numeric(out))
}

to_ngL <- function(value, unit) {
  out <- suppressWarnings(as.numeric(value))
  u <- tolower(str_squish(as.character(unit))); u[is.na(u)] <- ""
  u <- str_replace_all(u, "µ", "u")
  ug <- u %in% c("ug/l","u g/l","ugl","ug / l","ugl.","ug per l","ug_l","ug/l ")
  out[ug] <- out[ug] * 1000
  out
}

safe_max <- function(x) if (length(x)==0 || all(is.na(x))) NA_real_ else max(x, na.rm=TRUE)
safe_min <- function(x) if (length(x)==0 || all(is.na(x))) NA_real_ else min(x, na.rm=TRUE)
safe_q <- function(x, p) if (length(x)==0 || all(is.na(x))) NA_real_ else as.numeric(stats::quantile(x, p, na.rm=TRUE, names=FALSE))

parse_excel_date <- function(x) {
  if (inherits(x, "Date")) return(as.Date(x))
  if (inherits(x, c("POSIXct","POSIXt"))) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin="1899-12-30"))
  x_chr <- str_trim(as.character(x))
  x_chr[x_chr %in% c("", "NA", "N/A", "-", "NULL")] <- NA_character_
  x_chr <- str_replace(x_chr, "T.*$", "")
  x_chr <- str_replace(x_chr, "\\s+\\d{1,2}:\\d{2}.*$", "")
  d <- suppressWarnings(parse_date_time(
    x_chr,
    orders=c("ymd","mdy","dmy","Ymd","m/d/Y","m/d/y","Y-m-d"),
    tz="UTC"
  ))
  as.Date(d)
}

safe_min_date <- function(x) {
  d <- parse_excel_date(x)
  d <- d[!is.na(d)]
  if (length(d)==0) return(as.Date(NA))
  min(d)
}
safe_max_date <- function(x) {
  d <- parse_excel_date(x)
  d <- d[!is.na(d)]
  if (length(d)==0) return(as.Date(NA))
  max(d)
}

format_date_range <- function(dmin, dmax) {
  dmin <- as.Date(dmin); dmax <- as.Date(dmax)
  out <- rep(NA_character_, length(dmin))
  ok <- !is.na(dmin) & !is.na(dmax)
  same <- ok & (dmin == dmax)
  diff <- ok & (dmin != dmax)
  out[same] <- format(dmin[same], "%Y-%m-%d")
  out[diff] <- paste0(format(dmin[diff], "%Y-%m-%d"), "\u2013", format(dmax[diff], "%Y-%m-%d"))
  out
}

format_range <- function(xmin, xmax, digits=1) {
  xmin <- suppressWarnings(as.numeric(xmin))
  xmax <- suppressWarnings(as.numeric(xmax))
  out <- rep(NA_character_, length(xmin))
  ok <- is.finite(xmin) & is.finite(xmax)
  same <- ok & (xmin == xmax)
  diff <- ok & (xmin != xmax)
  out[same] <- format(round(xmin[same], digits), nsmall=digits, trim=TRUE)
  out[diff] <- paste0(
    format(round(xmin[diff], digits), nsmall=digits, trim=TRUE),
    "\u2013",
    format(round(xmax[diff], digits), nsmall=digits, trim=TRUE)
  )
  out
}

year_txt_from_dates <- function(dmin, dmax) {
  dmin <- as.Date(dmin); dmax <- as.Date(dmax)
  out <- rep(NA_character_, length(dmin))
  both <- !is.na(dmin) & !is.na(dmax)
  only_min <- !is.na(dmin) & is.na(dmax)
  only_max <- is.na(dmin) & !is.na(dmax)
  out[only_min] <- as.character(year(dmin[only_min]))
  out[only_max] <- as.character(year(dmax[only_max]))
  sameyr <- both & (year(dmin) == year(dmax))
  diffyr <- both & (year(dmin) != year(dmax))
  out[sameyr] <- as.character(year(dmin[sameyr]))
  out[diffyr] <- paste0(year(dmin[diffyr]), "\u2013", year(dmax[diffyr]))
  out
}

in_hi_bbox <- function(lat, lon) {
  lat <- suppressWarnings(as.numeric(lat))
  lon <- suppressWarnings(as.numeric(lon))
  !is.na(lat) & !is.na(lon) &
    lat >= HI_BBOX$ymin & lat <= HI_BBOX$ymax &
    lon >= HI_BBOX$xmin & lon <= HI_BBOX$xmax
}

bbox_expand <- function(lon, lat, pad = 0.25) {
  lon <- lon[is.finite(lon)]
  lat <- lat[is.finite(lat)]
  if (length(lon)==0 || length(lat)==0) return(c(xmin=HI_BBOX$xmin, xmax=HI_BBOX$xmax, ymin=HI_BBOX$ymin, ymax=HI_BBOX$ymax))
  xr <- range(lon); yr <- range(lat)
  dx <- diff(xr) * pad; dy <- diff(yr) * pad
  c(xmin = xr[1] - dx, xmax = xr[2] + dx,
    ymin = yr[1] - dy, ymax = yr[2] + dy)
}

date_from_filename_bws <- function(fname) {
  s <- tolower(as.character(fname)); s[is.na(s)] <- ""
  m1 <- str_match(s, "-(\\d{6})-");  d1 <- suppressWarnings(lubridate::mdy(m1[,2]))
  m1b <- str_match(s, "-(\\d{6})_"); d1b <- suppressWarnings(lubridate::mdy(m1b[,2]))
  m2 <- str_match(s, "(?:_|-)(20\\d{6})(?:\\D|$)"); d2 <- suppressWarnings(lubridate::ymd(m2[,2]))
  m3 <- str_match(s, "(20\\d{2})[-_ ](jan|january|feb|february|mar|march|apr|april|may|jun|june|jul|july|aug|august|sep|sept|september|oct|october|nov|november|dec|december)[-_ ](\\d{1,2})")
  month_map <- c(jan="01", january="01", feb="02", february="02", mar="03", march="03",
                 apr="04", april="04", may="05", jun="06", june="06", jul="07", july="07",
                 aug="08", august="08", sep="09", sept="09", september="09",
                 oct="10", october="10", nov="11", november="11", dec="12", december="12")
  ok <- !is.na(m3[,2]) & !is.na(m3[,3]) & !is.na(m3[,4])
  d3 <- rep(as.Date(NA), length(s))
  d3[ok] <- as.Date(paste0(m3[ok,2], "-", month_map[m3[ok,3]], "-", sprintf("%02d", as.integer(m3[ok,4]))))
  dplyr::coalesce(d1, d1b, d2, d3, as.Date(NA))
}

is_pfas_any <- function(analyte) {
  a <- toupper(str_squish(as.character(analyte))); a[is.na(a)] <- ""
  str_detect(a, "\\bPF[A-Z0-9]{2,}\\b|HFPO-DA|GENX|PERFLUORO|PFAS HAZARD INDEX|HAZARD INDEX|\\bAFFF\\b|\\bFTS\\b")
}
is_pfas_internal <- function(analyte) {
  a <- toupper(str_squish(as.character(analyte))); a[is.na(a)] <- ""
  is_pfas_any(a) & (
    str_detect(a, "\\(SURR\\)|\\bSURR\\b|SURROGATE|\\bINTERNAL\\b|\\bLABELED\\b|\\bIS\\b") |
      str_detect(a, "^(13C\\d+|\\d{1,2}C\\d+|18O\\d+|D\\d+|D\\d+\\-|D\\d+\\s)") |
      str_detect(a, "-D\\d+\\b|\\bD\\d+\\b")
  )
}
is_pfas_target <- function(analyte) is_pfas_any(analyte) & !is_pfas_internal(analyte)

normalize_pfas_target <- function(analyte) {
  a <- toupper(str_squish(as.character(analyte))); a[is.na(a)] <- ""
  a <- str_replace_all(a, "GENX", "HFPO-DA")
  a <- str_replace_all(a, "HFPO DA", "HFPO-DA")
  a <- str_replace_all(a, "PFAS HAZARD INDEX", "HI")
  a <- str_replace_all(a, "HAZARD INDEX", "HI")
  a <- str_replace_all(a, "PERFLUOROOCTANOIC ACID", "PFOA")
  a <- str_replace_all(a, "PERFLUOROOCTANESULFONIC ACID", "PFOS")
  a <- str_replace_all(a, "PERFLUOROHEXANESULFONIC ACID", "PFHXS")
  a <- str_replace_all(a, "PERFLUORONONANOIC ACID", "PFNA")
  a <- str_replace_all(a, "PERFLUOROBUTANESULFONIC ACID", "PFBS")
  a <- str_replace_all(a, "PERFLUOROBUTANOIC ACID", "PFBA")
  a <- str_replace_all(a, "PERFLUOROHEXANOIC ACID", "PFHXA")
  a <- str_replace_all(a, "PERFLUOROPENTANOIC ACID", "PFPEA")
  a <- str_replace_all(a, "PERFLUOROHEPTANOIC ACID", "PFHPA")
  a <- str_replace_all(a, "PERFLUORODECANOIC ACID", "PFDA")
  a <- str_replace_all(a, "PERFLUOROUNDECANOIC ACID", "PFUNA")
  a <- str_replace_all(a, "PERFLUOROTETRADECANOIC ACID", "PFTA")
  a <- str_replace_all(a, "PERFLUORO-3-METHOXYPROPANOIC ACID", "PFMPA")
  a <- str_replace_all(a, "PERFLUORO\\s*\\(2-ETHOXYETHANE\\)\\s*SULFONIC", "PFEESA")
  a <- str_replace_all(a, "PERFLUORO\\(2-ETHOXYETHANE\\)\\s*SULFONIC", "PFEESA")
  m <- str_match(a, "\\((PFOA|PFOS|PFHXS|PFNA|PFBS|PFBA|PFHXA|PFPEA|PFHPA|PFDA|PFUNA|HFPO-DA|HI|PFTA|PFMPA|PFEESA)\\)")
  if (!is.na(m[1,2])) return(m[1,2])
  m2 <- str_match(a, "\\b(PFOA|PFOS|PFHXS|PFNA|PFBS|PFBA|PFHXA|PFPEA|PFHPA|PFDA|PFUNA|HFPO-DA|HI|PFTA|PFMPA|PFEESA)\\b")
  if (!is.na(m2[1,2])) return(m2[1,2])
  a
}

pretty_well <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "_", " ")
  x <- str_replace_all(x, regex("^AIEA\\s*2$", ignore_case=TRUE), "Aiea Wells (P2)")
  x
}
base_group <- function(w) {
  s <- toupper(as.character(w)); s[is.na(s)] <- ""
  case_when(
    str_detect(s, "AIEA") ~ "AIEA",
    str_detect(s, "HALAWA") ~ "HALAWA",
    str_detect(s, "MOANALUA") ~ "MOANALUA",
    str_detect(s, "KAAMILO") ~ "KAAMILO",
    TRUE ~ s
  )
}

keep_specific_filter_factory <- function(events_by_well, DROP_CENTROIDS_MAIN=TRUE) {
  bases_with_specific <- events_by_well %>% filter(is_centroid==FALSE) %>% distinct(base) %>% pull(base)
  function(df) {
    if (!DROP_CENTROIDS_MAIN) return(df)
    if (!all(c("base","is_centroid") %in% names(df))) return(df)
    df %>% filter(!(is_centroid==TRUE & base %in% bases_with_specific))
  }
}

read_xlsx_clean <- function(path, sheet=NULL) {
  if (is.null(sheet)) read_excel(path) %>% clean_names() else read_excel(path, sheet=sheet) %>% clean_names()
}
write_cols_qc <- function(df, name) writeLines(names(df), con=file.path(DIR_QC, paste0("QC_cols_", name, ".txt")))

standardize_tops_stage <- function(df) {
  # Your WWTP extract uses "to_ps_stage" after clean_names()
  if (!"tops_stage" %in% names(df) && "to_ps_stage" %in% names(df)) df <- df %>% rename(tops_stage = to_ps_stage)
  df
}

# --- Standardize report_file to remove duplicate suffix like " (1).pdf"
std_report_file <- function(x) {
  x <- str_squish(as.character(x))
  # convert "PTA-KMR_PFAS_PASI (1).pdf" -> "PTA-KMR_PFAS_PASI.pdf"
  str_replace(x, "\\s*\\(\\d+\\)\\.pdf$", ".pdf")
}

# -------------------------
# 4) Load datasets
# -------------------------
bws <- read_csv(PATH_BWS, show_col_types = FALSE)

# EPA DW: try to force Collection Date column as date if exact header exists
nm <- names(read_xlsx(PATH_EPA_DW, n_max = 0))
types <- rep("guess", length(nm))
idx <- match("Collection Date", nm)
if (!is.na(idx)) types[idx] <- "date"
epa_dw_raw <- read_xlsx(PATH_EPA_DW, col_types = types) %>% clean_names()

epa_fed_raw <- read_xlsx_clean(PATH_EPA_FED)
epa_ind_raw <- read_xlsx_clean(PATH_EPA_IND)
epa_spill_raw <- read_xlsx_clean(PATH_EPA_SPILL)
epa_sf_raw <- read_xlsx_clean(PATH_EPA_SUPERFND)
epa_tr_raw <- read_xlsx_clean(PATH_EPA_TRANS)

hi_dw_sites_raw <- read_xlsx_clean(PATH_HI_DW_XLSX, sheet="Sample_Sites")
hi_dw_pos_raw   <- read_xlsx_clean(PATH_HI_DW_XLSX, sheet="Positive_Results")

wwtp_raw        <- read_xlsx_clean(PATH_HI_WW_XLSX, sheet="WWTP_Appendix6") %>% standardize_tops_stage()
landfill_raw    <- read_xlsx_clean(PATH_HI_WW_XLSX, sheet="Landfill_Appendix7") %>% standardize_tops_stage()
afff1_conc_raw  <- read_xlsx_clean(PATH_HI_WW_XLSX, sheet="AFFF_Site1_Concentrate") %>% standardize_tops_stage()
afff1_soil_raw  <- read_xlsx_clean(PATH_HI_WW_XLSX, sheet="AFFF_Site1_Soil") %>% standardize_tops_stage()
afff2_soil_raw  <- read_xlsx_clean(PATH_HI_WW_XLSX, sheet="AFFF_Site2_Soil") %>% standardize_tops_stage()
afff2_gw_raw    <- read_xlsx_clean(PATH_HI_WW_XLSX, sheet="AFFF_Site2_Groundwater") %>% standardize_tops_stage()

gw_raw          <- read_xlsx_clean(PATH_HI_GW_XLSX, sheet="Groundwater_Results")

# QC: record column names
write_cols_qc(epa_dw_raw, "EPA_DW")
write_cols_qc(hi_dw_sites_raw, "HI_DW_SampleSites")
write_cols_qc(hi_dw_pos_raw, "HI_DW_PositiveResults")
write_cols_qc(wwtp_raw, "HI_WWTP_Appendix6")
write_cols_qc(gw_raw, "HI_Groundwater_Results")

# -------------------------
# 5) Preprocess BWS -> event scaffolding
# -------------------------
bws2_raw <- bws %>%
  mutate(
    analyte = str_squish(analyte),
    unit = str_squish(unit),
    detected_flag = parse_bool(detected_flag),
    result_num = extract_num(result),
    
    report_date = suppressWarnings(mdy(generated_date)),
    file_date = date_from_filename_bws(source_file),
    sample_date = coalesce(file_date, report_date),
    month = floor_date(sample_date, "month"),
    
    sample_key = paste(batch, source_container, source_file,
                       coalesce(as.character(lab_sample_id), as.character(client_sample_id), "NA_SAMPLE"),
                       as.character(sample_date), sep="|"),
    
    well_name = str_squish(coalesce(well_name_match3, loc_label)),
    well_pretty = pretty_well(well_name),
    base = base_group(well_name),
    is_centroid = str_detect(tolower(well_name), "centroid"),
    
    lat = suppressWarnings(as.numeric(lat_match3)),
    lon = suppressWarnings(as.numeric(lon_match3)),
    has_coords = parse_bool(has_coords3),
    
    pfas_any = is_pfas_any(analyte),
    pfas_target = is_pfas_target(analyte)
  )

# Apply manuscript cut-off
bws2 <- bws2_raw %>% filter(!is.na(sample_date), sample_date <= END_DATE)

events_all <- bws2 %>%
  distinct(sample_key, well_name, well_pretty, base, is_centroid, month) %>%
  filter(!is.na(sample_key), !is.na(month))

events_by_well <- events_all %>%
  group_by(well_name, well_pretty, base, is_centroid) %>%
  summarise(n_events_all = n(), .groups="drop")

keep_specific_filter <- keep_specific_filter_factory(events_by_well, DROP_CENTROIDS_MAIN)

# PFAS-tested event indicator (any PFAS analyte present in the report for the event)
pfas_tested_events <- bws2 %>%
  group_by(sample_key, well_name, well_pretty, base, is_centroid, month) %>%
  summarise(pfas_tested = any(pfas_any, na.rm=TRUE), .groups="drop")

# PFAS-target long table (tested + detected flags)
bws_pfas_target <- bws2 %>%
  filter(pfas_target) %>%
  mutate(
    pfas = vapply(analyte, normalize_pfas_target, character(1)),
    value_std = if_else(pfas=="HI", result_num, to_ngL(result_num, unit)),
    unit_std  = if_else(pfas=="HI", "HI", "ng/L")
  )

# Event-PFAS table (one row per sample_key × PFAS)
bws_pfas_event <- bws_pfas_target %>%
  group_by(sample_key, well_name, well_pretty, base, is_centroid, month, pfas, unit_std) %>%
  summarise(
    detected = any(detected_flag, na.rm=TRUE),
    value_std = safe_max(value_std[detected_flag]),
    lat = first(lat), lon = first(lon), has_coords = first(has_coords),
    .groups="drop"
  )

# -------------------------
# 6) MAIN TABLE 1 — ALL wells, ALL PFAS tested (PFAS-specific denominators)
# -------------------------
# =========================
# Table 1 (FIXED): PFAS-tested denominator is WELL-level (not PFAS-level)
# ALL wells + ALL PFAS that were detected at least once
# =========================

# Well-level PFAS-tested denominator: event has any PFAS record
# (this matches how you defined "PFAS-tested events" in your manuscript Table 1)
well_tested_n <- pfas_tested_events %>%
  filter(pfas_tested == TRUE) %>%
  group_by(well_name, well_pretty, base, is_centroid) %>%
  summarise(`PFAS-tested events (n)` = n_distinct(sample_key), .groups="drop")

# PFAS-positive events + distribution among detects (PFAS-specific)
pfas_stats <- bws_pfas_event %>%
  filter(detected == TRUE) %>%
  group_by(well_name, well_pretty, base, is_centroid, pfas, unit_std) %>%
  summarise(
    `PFAS-positive events (n)` = n_distinct(sample_key),
    Median = safe_q(value_std, 0.50),
    `95th percentile` = safe_q(value_std, 0.95),
    Maximum = safe_max(value_std),
    .groups="drop"
  )

# Exceedances (PFAS in BENCH only)
exceed_events <- bws_pfas_event %>%
  inner_join(BENCH, by="pfas") %>%
  mutate(exceed = detected & !is.na(value_std) & value_std > benchmark_value) %>%
  group_by(well_name, well_pretty, base, is_centroid, pfas) %>%
  summarise(`Events > benchmark (n)` = sum(exceed, na.rm=TRUE), .groups="drop")

# Final Table 1
tab_main1 <- pfas_stats %>%
  left_join(well_tested_n, by=c("well_name","well_pretty","base","is_centroid")) %>%
  mutate(
    `% positive among tested` = round(
      100 * `PFAS-positive events (n)` / pmax(`PFAS-tested events (n)`, 1L), 1
    )
  ) %>%
  left_join(exceed_events, by=c("well_name","well_pretty","base","is_centroid","pfas")) %>%
  mutate(`Events > benchmark (n)` = if_else(
    pfas %in% BENCH$pfas,
    coalesce(`Events > benchmark (n)`, 0L),
    NA_integer_
  )) %>%
  transmute(
    Well = well_pretty,
    PFAS = recode(pfas, !!!PFAS_LABEL, .default = pfas),
    `PFAS-tested events (n)`,
    `PFAS-positive events (n)`,
    `% positive among tested`,
    Median,
    `95th percentile`,
    Maximum,
    `Events > benchmark (n)`
  ) %>%
  { if (DROP_CENTROIDS_MAIN) keep_specific_filter(.) else . } %>%
  arrange(Well, PFAS)

write_csv(tab_main1, file.path(DIR_MAIN_T, "Table1_MAIN_BWS_all_wells_all_PFAS_detected.csv"))

# -------------------------
# 7) MAIN FIGURE 1 — TOP 6 PFAS (by detected events), ALL wells
# -------------------------
pfas_rank <- bws_pfas_event %>%
  filter(detected, pfas!="HI") %>%
  count(pfas, sort=TRUE)

pfas_for_fig <- head(pfas_rank$pfas, N_PFAS_FIG1)

well_rank <- bws_pfas_event %>%
  filter(detected, pfas %in% pfas_for_fig) %>%
  group_by(well_name, well_pretty) %>%
  summarise(n_pos_events = n_distinct(sample_key), .groups="drop") %>%
  arrange(desc(n_pos_events))

wells_for_fig <- well_rank$well_name

fig1_df <- bws_pfas_event %>%
  filter(detected, pfas %in% pfas_for_fig, well_name %in% wells_for_fig, !is.na(month), pfas!="HI") %>%
  group_by(month, pfas, well_pretty) %>%
  summarise(max_ngL = safe_max(value_std), n_events = n_distinct(sample_key), .groups="drop") %>%
  filter(is.finite(max_ngL))

mcl_lines <- BENCH %>%
  filter(pfas %in% c("PFOA","PFOS"), pfas %in% unique(fig1_df$pfas)) %>%
  transmute(pfas, y=benchmark_value)

p_fig1 <- ggplot(fig1_df, aes(x=month, y=max_ngL, color=well_pretty, group=well_pretty)) +
  geom_line(linewidth=0.6, alpha=0.75) +
  geom_point(aes(size=n_events), alpha=0.6) +
  geom_hline(data=mcl_lines, aes(yintercept=y), linetype="dashed", linewidth=0.4, inherit.aes=FALSE) +
  facet_wrap(~pfas, scales="free_y", ncol=3,
             labeller = labeller(pfas = as_labeller(PFAS_LABEL, default = label_value))) +
  theme_bw(base_size=11) +
  theme(axis.text.x = element_text(angle=45, hjust=1),
        legend.position = if (SHOW_WELL_LEGEND_FIG1) "bottom" else "none") +
  guides(size=guide_legend(title="PFAS+ events")) +
  labs(x="Month", y="Max detected concentration (ng/L)", title="")

ggsave(file.path(DIR_MAIN_F, "Figure1_PFAS_over_time_top6PFAS_allwells.png"),
       p_fig1, width=15, height=6.8, dpi=300)

# -------------------------
# 8) MAIN TABLE 2 — Statewide DW detections (EPA UCMR + HIDOH report extract)
# -------------------------
epa_dw <- epa_dw_raw %>%
  mutate(
    state = trim_upper(state_territory_or_tribe),
    collection_date = parse_excel_date(collection_date),
    detected = trim_upper(result_at_or_above_ucmr_mrl) %in% c("YES","Y","TRUE","1"),
    result_ngL = extract_num(analytical_result_value_ng_l),
    mrl_ngL = extract_num(minimum_reporting_level_ng_l),
    pfas = vapply(contaminant, normalize_pfas_target, character(1)),
    site = str_squish(sample_point_name),
    pws_id = str_squish(pws_id),
    ucmr_cycle = str_squish(as.character(ucmr_cycle)),
    pws_name = str_squish(pws_name)
  ) %>%
  filter(state == "HI", !is.na(collection_date), collection_date <= END_DATE)

hi_dw_sites <- hi_dw_sites_raw %>%
  transmute(
    collection_date = parse_excel_date(collection_date),
    site = str_squish(pfas_sample_identification_sites),
    site_number = suppressWarnings(as.integer(site_number)),
    island = str_squish(island),
    pws_id = str_squish(pws_id)
  ) %>%
  filter(!is.na(site), site != "")

hi_dw_pos <- hi_dw_pos_raw %>%
  transmute(
    collection_date = parse_excel_date(collection_date),
    site = str_squish(sample_identification_site),
    pws_id = str_squish(pws_id),
    analyte = str_squish(analyte),
    pfas = vapply(analyte, normalize_pfas_target, character(1)),
    unit = str_squish(unit),
    result_ngL = to_ngL(extract_num(result), unit),
    rl_ngL = to_ngL(extract_num(reporting_limit_rl), unit),
    method = str_squish(method),
    note = str_squish(note_s)
  ) %>%
  filter(!is.na(pfas), !is.na(collection_date), collection_date <= END_DATE, !is.na(result_ngL))

write_csv(hi_dw_sites, file.path(DIR_SUP_T, "TableS_HIDOH_DW_sites_from_extract.csv"))
write_csv(hi_dw_pos,   file.path(DIR_SUP_T, "TableS_HIDOH_DW_positive_results_from_extract.csv"))

tab2_ucmr <- epa_dw %>%
  filter(detected == TRUE, !is.na(result_ngL), !is.na(site), site != "", !is.na(pws_id), pws_id != "") %>%
  group_by(pws_id, site, pfas, ucmr_cycle) %>%
  summarise(
    date_min = safe_min_date(collection_date),
    date_max = safe_max_date(collection_date),
    n = n(),
    res_min = safe_min(result_ngL),
    res_max = safe_max(result_ngL),
    max_ngL = safe_max(result_ngL),
    .groups="drop"
  ) %>%
  mutate(
    ucmr_num = str_extract(ucmr_cycle, "\\d+"),
    year_txt = year_txt_from_dates(date_min, date_max),
    Dataset = paste0("EPA UCMR ", ucmr_num, " (", year_txt, ")"),
    `Collection date(s)` = format_date_range(date_min, date_max),
    `Result range (ng/L)` = format_range(res_min, res_max, digits=1),
    `Max (ng/L)` = round(max_ngL, 1),
    `Exceeds EPA MCL (4 ng/L)` = case_when(
      pfas %in% c("PFOS","PFOA") & max_ngL > 4 ~ "Yes",
      pfas %in% c("PFOS","PFOA") ~ "No",
      TRUE ~ ""
    )
  ) %>%
  transmute(Dataset, `PWS ID`=pws_id, Site=site, PFAS=recode(pfas, !!!PFAS_LABEL, .default=pfas),
            `Collection date(s)`, n, `Result range (ng/L)`, `Max (ng/L)`, `Exceeds EPA MCL (4 ng/L)`)

tab2_hid <- hi_dw_pos %>%
  group_by(pws_id, site, pfas) %>%
  summarise(
    date_min = safe_min_date(collection_date),
    date_max = safe_max_date(collection_date),
    n = n(),
    res_min = safe_min(result_ngL),
    res_max = safe_max(result_ngL),
    max_ngL = safe_max(result_ngL),
    .groups="drop"
  ) %>%
  mutate(
    year_txt = year_txt_from_dates(date_min, date_max),
    Dataset = paste0("HIDOH report to EPA (", year_txt, ")"),
    `Collection date(s)` = format_date_range(date_min, date_max),
    `Result range (ng/L)` = format_range(res_min, res_max, digits=1),
    `Max (ng/L)` = round(max_ngL, 1),
    `Exceeds EPA MCL (4 ng/L)` = case_when(
      pfas %in% c("PFOS","PFOA") & max_ngL > 4 ~ "Yes",
      pfas %in% c("PFOS","PFOA") ~ "No",
      TRUE ~ ""
    )
  ) %>%
  transmute(Dataset, `PWS ID`=pws_id, Site=site, PFAS=recode(pfas, !!!PFAS_LABEL, .default=pfas),
            `Collection date(s)`, n, `Result range (ng/L)`, `Max (ng/L)`, `Exceeds EPA MCL (4 ng/L)`)

tab_main2 <- bind_rows(tab2_hid, tab2_ucmr) %>%
  mutate(
    `Collection date(s)` = as.character(`Collection date(s)`),
    `Result range (ng/L)` = as.character(`Result range (ng/L)`),
    `Exceeds EPA MCL (4 ng/L)` = as.character(`Exceeds EPA MCL (4 ng/L)`)
  ) %>%
  arrange(Dataset, `PWS ID`, Site, PFAS)

write_csv(tab_main2, file.path(DIR_MAIN_T, "Table2_MAIN_Statewide_DW_detections_EPA_UCMR_plus_HIDOH.csv"))

dw_detect_ucmr <- epa_dw %>%
  filter(detected == TRUE, !is.na(result_ngL)) %>%
  transmute(source="EPA UCMR (ECHO)", dataset=ucmr_cycle, collection_date, pws_id, pws_name, site,
            pfas=recode(pfas, !!!PFAS_LABEL, .default=pfas), result_ngL, mrl_ngL)
dw_detect_hid <- hi_dw_pos %>%
  transmute(source="HIDOH report to EPA (extract)", dataset="HIDOH report", collection_date, pws_id,
            pws_name=NA_character_, site,
            pfas=recode(pfas, !!!PFAS_LABEL, .default=pfas), result_ngL, mrl_ngL=rl_ngL)
dw_detect_all <- bind_rows(dw_detect_ucmr, dw_detect_hid) %>% arrange(collection_date, source, pws_id, site, pfas)
write_csv(dw_detect_all, file.path(DIR_SUP_T, "TableS_DW_detected_records_long.csv"))

# -------------------------
# 9) MAIN TABLE 3 — Groundwater maxima (NAVFAC extract)
# -------------------------
gw <- gw_raw %>%
  mutate(
    installation = str_squish(installation_standardized),
    sample_date = parse_excel_date(sample_date),
    field_sample_id = str_squish(field_sample_id),
    pfas = vapply(analyte_abbreviation, normalize_pfas_target, character(1)),
    detected = !is.na(final_result_numeric),
    unit_raw = str_squish(as.character(units)),
    unit = case_when(
      toupper(unit_raw) %in% c("NG_L","NG/L") ~ "ng/L",
      toupper(unit_raw) %in% c("UG_L","UG/L") ~ "ug/L",
      TRUE ~ unit_raw
    ),
    result_ngL = to_ngL(final_result_numeric, unit)
  ) %>%
  filter(!is.na(sample_date), sample_date <= END_DATE)

write_csv(gw, file.path(DIR_SUP_T, "TableS_Groundwater_results_long.csv"))

key_gw <- c("PFOS","PFOA","PFHXS","PFBS","PFNA")

tab_main3 <- gw %>%
  group_by(installation) %>%
  summarise(
    `Sampling period` = format_date_range(min(sample_date, na.rm=TRUE), max(sample_date, na.rm=TRUE)),
    `Field samples (n)` = n_distinct(paste(sample_date, field_sample_id, sep="|")),
    .groups="drop"
  ) %>%
  left_join(
    gw %>% filter(detected, pfas %in% key_gw) %>%
      group_by(installation, pfas) %>%
      summarise(max_ngL = safe_max(result_ngL), .groups="drop") %>%
      pivot_wider(names_from=pfas, values_from=max_ngL),
    by="installation"
  ) %>%
  transmute(
    Installation = installation,
    `Sampling period`,
    `Field samples (n)`,
    `Max PFOS (ng/L)` = PFOS,
    `Max PFOA (ng/L)` = PFOA,
    `Max PFHxS (ng/L)` = PFHXS,
    `Max PFBS (ng/L)` = PFBS,
    `Max PFNA (ng/L)` = PFNA
  ) %>%
  arrange(Installation)

write_csv(tab_main3, file.path(DIR_MAIN_T, "Table3_MAIN_Groundwater_maxima_by_installation.csv"))

# -------------------------
# 10) MAIN TABLE 4 — HIDOH field study summary across WWTP + landfill + AFFF
#     (creates: Table 4 summary ranges + supplemental site-level totals)
# -------------------------

safe_sum_group <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (all(is.na(x))) return(NA_real_)
  sum(x, na.rm=TRUE)
}

# Helpers to robustly pull columns that may vary across sheets
first_existing <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0) NA_character_ else hit[1]
}
pull_col <- function(df, candidates, default = NA_character_) {
  nm <- first_existing(df, candidates)
  if (is.na(nm)) return(rep(default, nrow(df)))
  df[[nm]]
}

standardize_media <- function(m) {
  m <- str_squish(as.character(m))
  mu <- toupper(m)
  case_when(
    str_detect(mu, "INFLUENT") ~ "Influent",
    str_detect(mu, "EFFLUENT") ~ "Effluent",
    str_detect(mu, "BIOSOLID") ~ "Biosolids",
    str_detect(mu, "COMPOST") ~ "Compost",
    str_detect(mu, "LEACH") ~ "Landfill leachate",
    str_detect(mu, "GROUND") ~ "Groundwater",
    str_detect(mu, "SOIL") ~ "Soil",
    str_detect(mu, "CONCENT") ~ "Concentrate",
    TRUE ~ m
  )
}

standardize_stage <- function(s) {
  s <- str_squish(as.character(s))
  su <- toupper(s)
  case_when(
    is.na(s) | s == "" ~ "Unspecified",
    str_detect(su, "PRE") ~ "Pre-TOPs",
    str_detect(su, "POST") ~ "Post-TOPs",
    TRUE ~ s
  )
}

standardize_unit_txt <- function(u) {
  u <- str_squish(as.character(u))
  u <- str_replace_all(u, "µ", "u")
  u
}

# Standardize any of the HIDOH sheets into a common long schema:
# (setting, site_id, media, tops_stage, unit, compound, value_num)
fieldstudy_longify <- function(df, setting, source_name, default_media = NA_character_) {
  
  df <- standardize_tops_stage(df)  # your helper: renames to_ps_stage -> tops_stage if needed
  
  site_id <- pull_col(df, c("facility_id","wwtp","wwtp_id","landfill","landfill_id",
                            "site_id","site","site_name","location","sample_site","station","id"),
                      default = source_name)
  
  media <- pull_col(df, c("media","matrix","sample_type","sample_matrix"),
                    default = default_media)
  
  tops_stage <- pull_col(df, c("tops_stage","tops","top_stage"),
                         default = NA_character_)
  
  unit <- pull_col(df, c("unit","units"),
                   default = NA_character_)
  
  compound <- pull_col(df, c("compound","analyte","parameter","chemical","pfas","analyte_name"),
                       default = NA_character_)
  
  value_raw <- pull_col(df, c("value","result","final_result_numeric","concentration","concentration_value"),
                        default = NA_character_)
  
  out <- tibble(
    setting = setting,
    source = source_name,
    site_id = str_squish(as.character(site_id)),
    media = standardize_media(dplyr::coalesce(str_squish(as.character(media)), default_media)),
    tops_stage = standardize_stage(tops_stage),
    unit = standardize_unit_txt(unit),
    compound = str_squish(as.character(compound)),
    value_num = extract_num(value_raw)
  ) %>%
    filter(!is.na(compound), compound != "", is.finite(value_num))
  
  out
}

# Build ONE combined long dataset across ALL HIDOH field study components you already load
fieldstudy_long <- bind_rows(
  fieldstudy_longify(wwtp_raw,       setting="WWTP",    source_name="WWTP_Appendix6",         default_media=NA_character_),
  fieldstudy_longify(landfill_raw,   setting="Landfill",source_name="Landfill_Appendix7",     default_media="Landfill leachate"),
  fieldstudy_longify(afff1_conc_raw, setting="AFFF",    source_name="AFFF_Site1_Concentrate", default_media="Concentrate"),
  fieldstudy_longify(afff1_soil_raw, setting="AFFF",    source_name="AFFF_Site1_Soil",        default_media="Soil"),
  fieldstudy_longify(afff2_soil_raw, setting="AFFF",    source_name="AFFF_Site2_Soil",        default_media="Soil"),
  fieldstudy_longify(afff2_gw_raw,   setting="AFFF",    source_name="AFFF_Site2_Groundwater", default_media="Groundwater")
)

# Apply your same exclusion rules (ultrashort + telomer-code)
fieldstudy_long2 <- fieldstudy_long %>%
  mutate(
    compound_u = trim_upper(compound),
    is_ultrashort = str_detect(compound_u, "^PFETA\\b|^PFPR"),
    is_telomer_code = str_detect(compound_u, "^[0-9]+:[0-9]+\\b"),
    is_excluded_total = is_ultrashort | is_telomer_code
  )

# Totals by SITE × MEDIA × TOPS STAGE
totals_by_site <- fieldstudy_long2 %>%
  group_by(setting, site_id, media, tops_stage, unit) %>%
  summarise(
    total_excluding = safe_sum_group(value_num[!is_excluded_total]),
    total_including = safe_sum_group(value_num),
    n_compounds_excl = sum(!is.na(value_num) & !is_excluded_total),
    .groups="drop"
  ) %>%
  filter(is.finite(total_excluding) | is.finite(total_including))

# -------------------------
# MAIN TABLE 4 (SUMMARY): ranges across sites for EVERY setting/media/stage
# -------------------------
tab_main4_summary <- totals_by_site %>%
  group_by(setting, media, tops_stage, unit) %>%
  summarise(
    `Sites with data (n)` = n_distinct(site_id),
    min_excl = safe_min(total_excluding),
    max_excl = safe_max(total_excluding),
    min_incl = safe_min(total_including),
    max_incl = safe_max(total_including),
    .groups="drop"
  ) %>%
  mutate(
    `Total PFAS range (excl.)` = format_range(min_excl, max_excl, digits=0),
    `Total PFAS range (incl.)` = format_range(min_incl, max_incl, digits=0)
  ) %>%
  select(
    Setting = setting,
    Media = media,
    `TOPs stage` = tops_stage,
    Unit = unit,
    `Sites with data (n)`,
    `Total PFAS range (excl.)`,
    `Total PFAS range (incl.)`
  ) %>%
  arrange(
    factor(Setting, levels=c("WWTP","Landfill","AFFF")),
    factor(Media, levels=c("Influent","Effluent","Biosolids","Compost",
                           "Landfill leachate","Groundwater","Soil","Concentrate")),
    factor(`TOPs stage`, levels=c("Pre-TOPs","Post-TOPs","Unspecified"))
  )

write_csv(
  tab_main4_summary,
  file.path(DIR_MAIN_T, "Table4_MAIN_FieldStudy_totalPFAS_summary_ranges.csv")
)

# -------------------------
# SUPPLEMENT: site-level totals (so you still have the detailed values)
# -------------------------
write_csv(
  totals_by_site,
  file.path(DIR_SUP_T, "TableS_FieldStudy_totalPFAS_by_site_media_stage.csv")
)

# OPTIONAL (if you also want a wide-format site table for quick viewing)
clean_key <- function(x) {
  x <- trimws(as.character(x))
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}
pick_one <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x)==0) NA_character_ else x[1]
}

tab_s4_sites_wide <- totals_by_site %>%
  mutate(
    total_txt = case_when(
      # mimic your original "excl (incl)" formatting when different
      is.finite(total_excluding) & is.finite(total_including) &
        abs(total_including - total_excluding) > 0.05 ~
        paste0(round(total_excluding), " (", round(total_including), ")"),
      is.finite(total_excluding) ~ as.character(round(total_excluding)),
      TRUE ~ as.character(round(total_including))
    ),
    col = paste0(clean_key(media), "_", clean_key(tops_stage), "_", clean_key(unit))
  ) %>%
  group_by(setting, site_id, col) %>%
  summarise(total_txt = pick_one(total_txt), .groups="drop") %>%
  tidyr::pivot_wider(id_cols=c(setting, site_id), names_from=col, values_from=total_txt) %>%
  arrange(setting, site_id)

write_csv(
  tab_s4_sites_wide,
  file.path(DIR_SUP_T, "TableS_FieldStudy_totalPFAS_by_site_WIDE.csv")
)
# -------------------------
# 11) MAIN TABLE 5 + supplemental EPA tables (Excel)
# -------------------------
epa_fed <- epa_fed_raw %>%
  mutate(
    state = trim_upper(state_territory_or_tribe),
    lat = suppressWarnings(as.numeric(latitude)),
    lon = suppressWarnings(as.numeric(longitude)),
    has_coords = in_hi_bbox(lat, lon),
    site_name = str_squish(site_name),
    federal_agency = str_squish(federal_agency)
  ) %>% filter(state=="HI")

epa_sf <- epa_sf_raw %>%
  mutate(
    state = trim_upper(state_territory_or_tribe),
    lat = suppressWarnings(as.numeric(latitude)),
    lon = suppressWarnings(as.numeric(longitude)),
    has_coords = in_hi_bbox(lat, lon),
    site_name = str_squish(site_name)
  ) %>% filter(state=="HI")

epa_ind <- epa_ind_raw %>%
  mutate(
    state = trim_upper(state),
    lat = suppressWarnings(as.numeric(latitude)),
    lon = suppressWarnings(as.numeric(longitude)),
    has_coords = in_hi_bbox(lat, lon),
    facility = str_squish(facility),
    industry_category = str_squish(industry)
  ) %>% filter(state=="HI")

epa_spill <- epa_spill_raw %>%
  mutate(
    state = trim_upper(state),
    incident_date = parse_excel_date(date),
    amount = extract_num(amount_of_material),
    unit = str_squish(unit),
    lat = suppressWarnings(as.numeric(latitude)),
    lon = suppressWarnings(as.numeric(longitude)),
    has_coords = in_hi_bbox(lat, lon),
    material_involved = str_squish(material_involved),
    inc_type = str_squish(inc_type),
    responsible_org_type = str_squish(responsible_org_type)
  ) %>% filter(state=="HI") %>% filter(is.na(incident_date) | incident_date <= END_DATE)

epa_tr <- epa_tr_raw %>%
  mutate(
    state = trim_upper(generator_location_state),
    date_shipped = parse_excel_date(date_shipped),
    lat = suppressWarnings(as.numeric(latitude)),
    lon = suppressWarnings(as.numeric(longitude)),
    has_coords = in_hi_bbox(lat, lon),
    generator_name = str_squish(generator_name),
    des_state = trim_upper(des_fac_location_state),
    manifest_tracking_number = str_squish(manifest_tracking_number)
  ) %>% filter(state=="HI") %>% filter(is.na(date_shipped) | date_shipped <= END_DATE)

n_industry <- epa_ind %>% filter(!is.na(facility), facility!="") %>% distinct(facility) %>% nrow()
top_ind <- epa_ind %>% filter(!is.na(facility), facility!="") %>% distinct(facility, industry_category) %>% count(industry_category, sort=TRUE)

n_superfund <- epa_sf %>% filter(!is.na(site_name), site_name!="") %>% distinct(site_name) %>% nrow()
n_federal <- epa_fed %>% filter(!is.na(site_name), site_name!="") %>% distinct(site_name) %>% nrow()

fed_branch <- epa_fed %>%
  mutate(branch = case_when(
    str_detect(toupper(federal_agency), "ARMY") ~ "Army",
    str_detect(toupper(federal_agency), "NAVY") ~ "Navy",
    str_detect(toupper(federal_agency), "AIR\\s*FORCE") ~ "Air Force",
    TRUE ~ "Other/Unknown"
  )) %>%
  filter(!is.na(site_name), site_name!="") %>%
  distinct(site_name, branch) %>%
  count(branch, sort=TRUE)

spill_afff <- epa_spill %>% filter(str_detect(toupper(material_involved), "AFFF"))
n_spills_afff <- spill_afff %>% filter(!is.na(seqnos)) %>% distinct(seqnos) %>% nrow()
mean_amount_gal <- spill_afff %>% filter(str_detect(toupper(unit), "GALLON"), is.finite(amount)) %>%
  summarise(mean_gal = mean(amount, na.rm=TRUE)) %>% pull(mean_gal)

n_transfers <- epa_tr %>% filter(!is.na(manifest_tracking_number), manifest_tracking_number!="") %>%
  distinct(manifest_tracking_number) %>% nrow()
top_generators <- epa_tr %>% filter(!is.na(manifest_tracking_number), manifest_tracking_number!="",
                                    !is.na(generator_name), generator_name!="") %>%
  distinct(manifest_tracking_number, generator_name) %>% count(generator_name, sort=TRUE) %>% slice_head(n=3)

tab_main5 <- tibble(
  Layer = c(
    "Industry sectors (potential PFAS handling)",
    paste0("  - ", top_ind$industry_category),
    "Superfund sites with PFAS detections",
    "Federal sites (known/suspected PFAS)",
    paste0("  - ", fed_branch$branch),
    "Spills (AFFF-related calls)",
    "  - Mean amount (gallons; where reported)",
    "Transfers (RCRA e-Manifest keyword hits)",
    paste0("  - ", top_generators$generator_name)
  ),
  N = c(
    n_industry,
    top_ind$n,
    n_superfund,
    n_federal,
    fed_branch$n,
    n_spills_afff,
    ifelse(is.finite(mean_amount_gal), round(mean_amount_gal, 1), NA_real_),
    n_transfers,
    top_generators$n
  )
)

write_csv(tab_main5, file.path(DIR_MAIN_T, "Table5_MAIN_EPA_layers_sources_spills_transfers.csv"))

write_csv(top_ind, file.path(DIR_SUP_T, "TableS_EPA_industrial_sectors_by_category.csv"))
write_csv(epa_spill %>% count(inc_type, sort=TRUE), file.path(DIR_SUP_T, "TableS_EPA_spills_by_incident_type.csv"))
write_csv(epa_spill %>% count(responsible_org_type, sort=TRUE), file.path(DIR_SUP_T, "TableS_EPA_spills_by_responsible_org.csv"))
write_csv(epa_tr %>% count(generator_name, sort=TRUE) %>% slice_head(n=40), file.path(DIR_SUP_T, "TableS_EPA_transfers_top_generators.csv"))
write_csv(epa_tr %>% count(des_state, sort=TRUE), file.path(DIR_SUP_T, "TableS_EPA_transfers_destination_states.csv"))

# # -------------------------
# # 12) FIGURE 2 (optional; requires internet to download Neighborhood Board GeoJSON)
# # -------------------------
# make_fig2 <- function() {
#   NB_DATASET_ID <- "f77ece67e30e46e7b38edac6d199aab5_5"
#   nb_file <- file.path(DIR_GEO, paste0(NB_DATASET_ID, ".geojson"))
#   nb_url_1 <- paste0("https://opendata.arcgis.com/datasets/", NB_DATASET_ID, ".geojson")
#   nb_url_2 <- paste0("https://opendata.arcgis.com/api/v3/datasets/", NB_DATASET_ID, "/downloads/data?format=geojson&spatialRefId=4326")
#   
#   if (!file.exists(nb_file) || file.info(nb_file)$size < 1000) {
#     ok <- tryCatch({
#       download.file(nb_url_1, nb_file, mode="wb", quiet=TRUE)
#       file.exists(nb_file) && file.info(nb_file)$size > 1000
#     }, error=function(e) FALSE)
#     if (!ok) {
#       ok2 <- tryCatch({
#         download.file(nb_url_2, nb_file, mode="wb", quiet=TRUE)
#         file.exists(nb_file) && file.info(nb_file)$size > 1000
#       }, error=function(e) FALSE)
#       if (!ok2) stop("Failed to download NB GeoJSON.")
#     }
#   }
#   
#   nb <- st_read(nb_file, quiet=TRUE) %>% st_transform(4326) %>%
#     mutate(
#       nb_name = if_else(!is.na(sd_desc) & sd_desc != "", sd_desc, sd_desc2),
#       nb_name = str_replace(nb_name, "^\\s*(NB\\s*)?\\d+\\s*:\\s*", ""),
#       nb_name = str_squish(nb_name),
#       nb_name = str_trunc(nb_name, 28),
#       label_ok = !str_detect(tolower(nb_name), "at-large")
#     )
#   
#   # Panel B: BWS wells points (max across detected PFAS values)
#   bws_oahu <- bws_pfas_event %>%
#     filter(detected, has_coords, !is.na(lat) & !is.na(lon)) %>%
#     group_by(well_name, well_pretty) %>%
#     summarise(lat=first(lat), lon=first(lon), max_pfas_ngL=safe_max(value_std), .groups="drop") %>%
#     filter(is.finite(max_pfas_ngL))
#   
#   bws_pts <- st_as_sf(bws_oahu, coords=c("lon","lat"), crs=4326)
#   
#   # Panel A: EPA layers (sources/spills/transfers)
#   ind_map <- epa_ind %>% filter(has_coords) %>% distinct(facility, lat, lon) %>%
#     transmute(group="Sources", name=facility, lat, lon)
#   fed_map <- epa_fed %>% filter(has_coords) %>% distinct(site_name, lat, lon) %>%
#     transmute(group="Sources", name=site_name, lat, lon)
#   sf_map <- epa_sf %>% filter(has_coords) %>% distinct(site_name, lat, lon) %>%
#     transmute(group="Sources", name=site_name, lat, lon)
#   spill_map <- spill_afff %>% filter(has_coords) %>% distinct(seqnos, lat, lon, inc_type) %>%
#     transmute(group="Spills", name=as.character(seqnos), lat, lon)
#   tr_map <- epa_tr %>% filter(has_coords) %>%
#     group_by(generator_name, lat, lon) %>%
#     summarise(n_manifests=n_distinct(manifest_tracking_number), .groups="drop") %>%
#     transmute(group="Emissions/Transfers", name=generator_name, lat, lon, weight=n_manifests)
#   
#   epa_map_pts <- bind_rows(ind_map, fed_map, sf_map, spill_map, tr_map)
#   epa_sf_pts <- st_as_sf(epa_map_pts, coords=c("lon","lat"), crs=4326)
#   
#   coast <- rnaturalearth::ne_coastline(scale="large", returnclass="sf") %>% st_transform(4326)
#   
#   bb_epa <- bbox_expand(epa_map_pts$lon, epa_map_pts$lat, pad=0.15)
#   bb_oahu <- bbox_expand(bws_oahu$lon, bws_oahu$lat, pad=0.35)
#   
#   coast_epa <- st_crop(coast, st_bbox(bb_epa, crs=st_crs(4326)))
#   coast_oahu <- st_crop(coast, st_bbox(bb_oahu, crs=st_crs(4326)))
#   
#   nb_crop <- st_crop(nb, st_bbox(bb_oahu, crs=st_crs(4326)))
#   nb_lab <- st_point_on_surface(nb_crop)
#   xy <- st_coordinates(nb_lab)
#   nb_lab <- nb_crop %>% mutate(lbl_x = xy[,1], lbl_y = xy[,2]) %>% filter(label_ok)
#   
#   p_epa <- ggplot() +
#     geom_sf(data=coast_epa, color="grey60", linewidth=0.35) +
#     geom_sf(data=epa_sf_pts, aes(color=group, shape=group), size=1.8, alpha=0.85) +
#     scale_shape_manual(values=c("Sources"=17, "Spills"=16, "Emissions/Transfers"=15)) +
#     coord_sf(xlim=c(bb_epa["xmin"], bb_epa["xmax"]), ylim=c(bb_epa["ymin"], bb_epa["ymax"]), expand=FALSE) +
#     theme_void(base_size=11) +
#     labs(color=NULL, shape=NULL) +
#     theme(legend.position="bottom")
#   
#   p_bws_nb <- ggplot() +
#     geom_sf(data=coast_oahu, color="grey70", linewidth=0.35) +
#     geom_sf(data=nb_crop, fill=NA, color="grey75", linewidth=0.35) +
#     geom_text(data=nb_lab, aes(x=lbl_x, y=lbl_y, label=nb_name),
#               size=3, color="grey20", check_overlap=TRUE) +
#     geom_sf(data=bws_pts, aes(fill=max_pfas_ngL),
#             shape=21, color="black", size=3.0, stroke=0.9, alpha=0.95) +
#     scale_fill_distiller(palette="Blues", direction=1) +
#     coord_sf(xlim=c(bb_oahu["xmin"], bb_oahu["xmax"]), ylim=c(bb_oahu["ymin"], bb_oahu["ymax"]), expand=FALSE) +
#     theme_void(base_size=11) +
#     labs(fill="Max PFAS (ng/L)") +
#     theme(legend.position="bottom")
#   
#   p_fig2 <- (p_epa | p_bws_nb) + plot_layout(guides="collect")
#   ggsave(file.path(DIR_MAIN_F, "Figure2_EPA_layers_and_BWS_NeighborhoodBoards.png"),
#          p_fig2, width=14, height=6, dpi=300)
#   invisible(TRUE)
# }
# 
# fig2_ok <- tryCatch(make_fig2(), error=function(e) { warning("Figure 2 skipped: ", conditionMessage(e)); invisible(FALSE) })
# 




# -------------------------
# 12) FIGURE 2 (optional; requires internet to download Neighborhood Board GeoJSON)
#     REVISED: add JBPHH points + bigger left panel + better PFAS color scale
#              + shape indicates dataset (BWS vs JBPHH)
#              + left-panel zoom box showing right-panel extent
#              + make "Sources" (green triangles) more transparent so red/blue show
# -------------------------
make_fig2 <- function() {
  
  # ---- Local helpers (self-contained)
  bbox_expand_minpad <- function(lon, lat, pad = 0.25, min_pad_deg = 0.03) {
    lon <- lon[is.finite(lon)]
    lat <- lat[is.finite(lat)]
    if (length(lon)==0 || length(lat)==0) {
      return(c(xmin=-158.35, xmax=-157.60, ymin=21.15, ymax=21.75))
    }
    xr <- range(lon); yr <- range(lat)
    dx <- max(diff(xr) * pad, min_pad_deg)
    dy <- max(diff(yr) * pad, min_pad_deg)
    c(xmin = xr[1] - dx, xmax = xr[2] + dx,
      ymin = yr[1] - dy, ymax = yr[2] + dy)
  }
  
  parse_dms_latlon <- function(x) {
    x <- str_squish(as.character(x))
    
    # DMS pattern: 21°22'28.7"N 157°53'44.7"W
    m <- str_match(
      x,
      "(\\d{1,3})\\D+(\\d{1,2})\\D+(\\d{1,2}(?:\\.\\d+)?)\\D*([NS])\\s+(\\d{1,3})\\D+(\\d{1,2})\\D+(\\d{1,2}(?:\\.\\d+)?)\\D*([EW])"
    )
    lat <- suppressWarnings(as.numeric(m[,2]) + as.numeric(m[,3])/60 + as.numeric(m[,4])/3600)
    lon <- suppressWarnings(as.numeric(m[,6]) + as.numeric(m[,7])/60 + as.numeric(m[,8])/3600)
    lat[m[,5] == "S"] <- -lat[m[,5] == "S"]
    lon[m[,9] == "W"] <- -lon[m[,9] == "W"]
    out <- tibble(lat=lat, lon=lon)
    
    # Decimal fallback: "21.37, -157.89"
    need <- !is.finite(out$lat) | !is.finite(out$lon)
    if (any(need)) {
      dec <- str_match(x[need], "(-?\\d{1,2}\\.\\d+)\\s*,\\s*(-?\\d{1,3}\\.\\d+)")
      out$lat[need] <- suppressWarnings(as.numeric(dec[,2]))
      out$lon[need] <- suppressWarnings(as.numeric(dec[,3]))
    }
    out
  }
  
  # ---- 0) Neighborhood Board GeoJSON download/read
  NB_DATASET_ID <- "f77ece67e30e46e7b38edac6d199aab5_5"
  nb_file <- file.path(DIR_GEO, paste0(NB_DATASET_ID, ".geojson"))
  nb_url_1 <- paste0("https://opendata.arcgis.com/datasets/", NB_DATASET_ID, ".geojson")
  nb_url_2 <- paste0("https://opendata.arcgis.com/api/v3/datasets/", NB_DATASET_ID,
                     "/downloads/data?format=geojson&spatialRefId=4326")
  
  if (!file.exists(nb_file) || file.info(nb_file)$size < 1000) {
    ok <- tryCatch({
      download.file(nb_url_1, nb_file, mode="wb", quiet=TRUE)
      file.exists(nb_file) && file.info(nb_file)$size > 1000
    }, error=function(e) FALSE)
    if (!ok) {
      ok2 <- tryCatch({
        download.file(nb_url_2, nb_file, mode="wb", quiet=TRUE)
        file.exists(nb_file) && file.info(nb_file)$size > 1000
      }, error=function(e) FALSE)
      if (!ok2) stop("Failed to download NB GeoJSON.")
    }
  }
  
  nb <- st_read(nb_file, quiet=TRUE) %>% st_transform(4326) %>%
    mutate(
      nb_name = if_else(!is.na(sd_desc) & sd_desc != "", sd_desc, sd_desc2),
      nb_name = str_replace(nb_name, "^\\s*(NB\\s*)?\\d+\\s*:\\s*", ""),
      nb_name = str_squish(nb_name),
      nb_name = str_trunc(nb_name, 28),
      label_ok = !str_detect(tolower(nb_name), "at-large")
    )
  
  # ---- Panel B dataset 1: BWS wells (max across detected PFAS values) — exclude HI
  bws_oahu <- bws_pfas_event %>%
    filter(detected, has_coords, !is.na(lat) & !is.na(lon), pfas != "HI") %>%
    group_by(well_name, well_pretty) %>%
    summarise(
      lat = first(lat),
      lon = first(lon),
      max_pfas_ngL = safe_max(value_std),
      .groups="drop"
    ) %>%
    filter(is.finite(max_pfas_ngL)) %>%
    transmute(id = well_pretty, dataset = "BWS", lat, lon, max_pfas_ngL)
  
  # ---- Panel B dataset 2: JBPHH points (from paths)
  jb_loc_raw <- read_xlsx_clean(PATH_JBPHH_LOC_XLSX)
  jb_gw_raw  <- read_xlsx_clean(PATH_JBPHH_GW_XLSX)
  
  jb_loc <- jb_loc_raw %>%
    transmute(
      location_id = str_squish(as.character(location_id)),
      location_txt = str_squish(as.character(location))
    ) %>%
    bind_cols(parse_dms_latlon(.$location_txt)) %>%
    distinct(location_id, .keep_all=TRUE)
  
  jb_gw <- jb_gw_raw %>%
    transmute(
      location_id = str_squish(as.character(location_id)),
      sample_date = parse_excel_date(sampling_date),
      analyte = str_squish(as.character(analyte_name)),
      pfas = vapply(analyte, normalize_pfas_target, character(1)),
      value_std = extract_num(validated_results),
      result_txt = trim_upper(results)
    ) %>%
    mutate(
      detected = result_txt %in% c("DETECTION","DETECTED","POSITIVE","YES","Y") |
        (is.finite(value_std) & value_std > 0)
    ) %>%
    filter(!is.na(sample_date), sample_date <= END_DATE, !is.na(pfas), is.finite(value_std)) %>%
    left_join(jb_loc, by="location_id")
  
  jb_oahu <- jb_gw %>%
    filter(detected, is.finite(lat), is.finite(lon), pfas != "HI") %>%
    group_by(location_id) %>%
    summarise(
      lat = first(lat),
      lon = first(lon),
      max_pfas_ngL = safe_max(value_std),
      .groups="drop"
    ) %>%
    filter(is.finite(max_pfas_ngL)) %>%
    transmute(id = location_id, dataset = "JBPHH", lat, lon, max_pfas_ngL)
  
  # Combine BWS + JBPHH for panel B
  oahu_pts_df <- bind_rows(bws_oahu, jb_oahu)
  if (nrow(oahu_pts_df) < 1) stop("Figure 2: no BWS/JBPHH points available for Oahu panel.")
  oahu_pts_sf <- st_as_sf(oahu_pts_df, coords=c("lon","lat"), crs=4326)
  
  # ---- Panel A: EPA layers (sources/spills/transfers)
  ind_map <- epa_ind %>% filter(has_coords) %>% distinct(facility, lat, lon) %>%
    transmute(group="Sources", name=facility, lat, lon)
  fed_map <- epa_fed %>% filter(has_coords) %>% distinct(site_name, lat, lon) %>%
    transmute(group="Sources", name=site_name, lat, lon)
  sf_map <- epa_sf %>% filter(has_coords) %>% distinct(site_name, lat, lon) %>%
    transmute(group="Sources", name=site_name, lat, lon)
  spill_map <- spill_afff %>% filter(has_coords) %>% distinct(seqnos, lat, lon) %>%
    transmute(group="Spills", name=as.character(seqnos), lat, lon)
  tr_map <- epa_tr %>% filter(has_coords) %>%
    group_by(generator_name, lat, lon) %>%
    summarise(n_manifests=n_distinct(manifest_tracking_number), .groups="drop") %>%
    transmute(group="Emissions/Transfers", name=generator_name, lat, lon)
  
  epa_map_pts <- bind_rows(ind_map, fed_map, sf_map, spill_map, tr_map)
  epa_sf_pts <- st_as_sf(epa_map_pts, coords=c("lon","lat"), crs=4326)
  
  # ---- Coastline + bboxes
  coast <- rnaturalearth::ne_coastline(scale="large", returnclass="sf") %>% st_transform(4326)
  
  # Left panel: tight HI bbox (reduces whitespace and makes islands bigger)
  HI_BBOX_FIG2 <- c(xmin=-160.6, xmax=-154.5, ymin=18.8, ymax=22.6)
  coast_epa <- st_crop(coast, st_bbox(HI_BBOX_FIG2, crs=st_crs(4326)))
  
  # Right panel bbox based on combined (BWS + JBPHH) points
  bb_oahu <- bbox_expand_minpad(oahu_pts_df$lon, oahu_pts_df$lat, pad=0.45, min_pad_deg=0.05)
  coast_oahu <- st_crop(coast, st_bbox(bb_oahu, crs=st_crs(4326)))
  
  # Zoom box geometry for left panel (matches right panel extent)
  zoom_box <- st_as_sfc(st_bbox(bb_oahu, crs=st_crs(4326))) %>%
    st_sf(geometry = .)
  
  # Neighborhood Boards cropped to the right panel
  nb_crop <- st_crop(nb, st_bbox(bb_oahu, crs=st_crs(4326)))
  nb_lab <- st_point_on_surface(nb_crop)
  xy <- st_coordinates(nb_lab)
  nb_lab <- nb_crop %>% mutate(lbl_x = xy[,1], lbl_y = xy[,2]) %>% filter(label_ok)
  
  # ---- PFAS fill scale: log10 + viridis + squish outliers (more distinct)
  lims <- stats::quantile(oahu_pts_df$max_pfas_ngL, probs=c(0.01, 0.99), na.rm=TRUE)
  lims[1] <- max(lims[1], 0.1)
  
  # ---- Panel A plot (EPA) + zoom box
  p_epa <- ggplot() +
    geom_sf(data=coast_epa, color="grey60", linewidth=0.35) +
    
    # Draw Sources first with lower alpha so other layers show
    geom_sf(
      data = epa_sf_pts %>% dplyr::filter(group == "Sources"),
      aes(color=group, shape=group),
      size=1.6, alpha=0.35
    ) +
    # Draw Spills + Emissions/Transfers on top
    geom_sf(
      data = epa_sf_pts %>% dplyr::filter(group != "Sources"),
      aes(color=group, shape=group),
      size=1.8, alpha=0.90
    ) +
    
    geom_sf(data=zoom_box, fill=NA, color="black", linewidth=0.6) +
    annotate("text",
             x = bb_oahu["xmin"], y = bb_oahu["ymax"],
             label = "", hjust = 0, vjust = -0.4, size = 1) +
    scale_shape_manual(values=c("Sources"=17, "Spills"=16, "Emissions/Transfers"=15)) +
    coord_sf(xlim=c(HI_BBOX_FIG2["xmin"], HI_BBOX_FIG2["xmax"]),
             ylim=c(HI_BBOX_FIG2["ymin"], HI_BBOX_FIG2["ymax"]), expand=FALSE) +
    theme_void(base_size=11) +
    labs(color=NULL, shape=NULL)
  
  # ---- Panel B plot (Neighborhood Boards + BWS + JBPHH)
  p_oahu_nb <- ggplot() +
    geom_sf(data=coast_oahu, color="grey70", linewidth=0.35) +
    geom_sf(data=nb_crop, fill=NA, color="grey75", linewidth=0.35) +
    geom_text(data=nb_lab, aes(x=lbl_x, y=lbl_y, label=nb_name),
              size=3, color="grey20", check_overlap=TRUE) +
    geom_sf(
      data=oahu_pts_sf,
      aes(fill=max_pfas_ngL, shape=dataset),
      color="black", size=3.2, stroke=0.9, alpha=0.95
    ) +
    # Fill-able shapes
    scale_shape_manual(values=c("BWS"=21, "JBPHH"=24)) +
    scale_fill_viridis_c(
      option = "C",
      trans  = "log10",
      breaks = scales::log_breaks(n=6),
      limits = lims,
      oob    = scales::squish
    ) +
    coord_sf(xlim=c(bb_oahu["xmin"], bb_oahu["xmax"]),
             ylim=c(bb_oahu["ymin"], bb_oahu["ymax"]), expand=FALSE) +
    theme_void(base_size=11) +
    labs(fill="Max PFAS (ng/L)\n(log10)", shape=NULL) +
    guides(fill = guide_colorbar(barwidth = 10, barheight = 0.6))
  
  # ---- Combine (left panel bigger) + legends bottom
  p_fig2 <- (p_epa | p_oahu_nb) +
    plot_layout(widths=c(2.2, 1.0), guides="collect") &
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      plot.background  = element_rect(fill="white", color=NA),
      panel.background = element_rect(fill="white", color=NA)
    )
  
  ggsave(
    file.path(DIR_MAIN_F, "Figure2_EPA_layers_and_Oahu_NeighborhoodBoards_BWS_JBPHH.png"),
    p_fig2, width=16, height=6.2, dpi=300, bg="white"
  )
  
  invisible(TRUE)
}

fig2_ok <- tryCatch(
  make_fig2(),
  error=function(e) { warning("Figure 2 skipped: ", conditionMessage(e)); invisible(FALSE) }
)






# -------------------------
# 13) Trend model (Supplement): PFAS positivity over time
# -------------------------
KEY_PFAS_FOR_MODEL <- c("PFOA","PFOS","PFHXS","PFNA","HFPO-DA")

pfas_pos_event <- bws_pfas_event %>%
  filter(pfas %in% KEY_PFAS_FOR_MODEL) %>%
  group_by(sample_key) %>%
  summarise(pfas_pos_event = any(detected, na.rm=TRUE), .groups="drop")

events_model <- pfas_tested_events %>%
  filter(pfas_tested == TRUE) %>%
  left_join(pfas_pos_event, by="sample_key") %>%
  mutate(pfas_pos_event = coalesce(pfas_pos_event, FALSE))

well_month <- events_model %>%
  group_by(well_name, month) %>%
  summarise(
    n_events_total = n(),
    n_pfas_pos_events = sum(pfas_pos_event, na.rm=TRUE),
    .groups="drop"
  ) %>%
  arrange(month) %>%
  mutate(t = as.integer(factor(month, levels=sort(unique(month)))) - 1L)

well_month_model <- well_month %>%
  group_by(well_name) %>%
  filter(n() >= 6) %>%
  ungroup()

write_csv(well_month_model, file.path(DIR_QC, "QC_model_input_well_month_counts.csv"))

if (nrow(well_month_model) < 1) stop("Trend model: no wells with >= 6 months of data.")

fit_binom <- glm(
  cbind(n_pfas_pos_events, n_events_total - n_pfas_pos_events) ~ t + well_name,
  family = quasibinomial(),
  data = well_month_model
)

beta <- coef(summary(fit_binom))["t","Estimate"]
se   <- coef(summary(fit_binom))["t","Std. Error"]
pval <- coef(summary(fit_binom))["t","Pr(>|t|)"]

tab_trend_model <- tibble::tibble(
  model = "Quasi-binomial (well fixed effects)",
  outcome = paste0("PFAS-positive event (any of ", paste(KEY_PFAS_FOR_MODEL, collapse=", "), ")"),
  OR_per_month = exp(beta),
  CI95_low = exp(beta - 1.96*se),
  CI95_high = exp(beta + 1.96*se),
  p_value = pval,
  n_wells = n_distinct(well_month_model$well_name),
  n_well_month = nrow(well_month_model),
  n_events_total = sum(well_month_model$n_events_total),
  n_pfas_pos_events = sum(well_month_model$n_pfas_pos_events)
)

write_csv(tab_trend_model, file.path(DIR_SUP_T, "TableS_MODEL_PFASpos_trend.csv"))
tab_trend_model



# -------------------------
# 15) SUPPLEMENT — Additional military PFAS datasets
#     A) PFAS_* PASI report extract (soil/sediment/groundwater)
#     B) JBPHH groundwater dataset (with coordinates)
#     + Fix FigureS (bbox/background) + run Trend model (Section 13) if missing
# -------------------------

# ---- small helper: detect flag from qualifier (PASI tables)
detected_from_qualifier <- function(q) {
  q <- trim_upper(q)
  q[is.na(q)] <- ""
  # typical lab qualifiers: U, UJ = non-detect; anything else treat as detected
  !str_detect(q, "^U")
}

# ---- robust bbox with minimum padding (prevents overly-tight crop)
bbox_expand_minpad <- function(lon, lat, pad = 0.35, min_pad_deg = 0.03) {
  lon <- lon[is.finite(lon)]
  lat <- lat[is.finite(lat)]
  if (length(lon)==0 || length(lat)==0) {
    # fallback to your HI_BBOX if available, otherwise a safe Oahu-ish window
    if (exists("HI_BBOX")) {
      return(c(xmin=HI_BBOX$xmin, xmax=HI_BBOX$xmax, ymin=HI_BBOX$ymin, ymax=HI_BBOX$ymax))
    } else {
      return(c(xmin=-158.4, xmax=-157.5, ymin=21.1, ymax=21.8))
    }
  }
  xr <- range(lon); yr <- range(lat)
  dx <- max(diff(xr) * pad, min_pad_deg)
  dy <- max(diff(yr) * pad, min_pad_deg)
  c(xmin = xr[1] - dx, xmax = xr[2] + dx,
    ymin = yr[1] - dy, ymax = yr[2] + dy)
}

# -------------------------
# 15A) Military PASI extract (REVISED): de-dup duplicated PDFs + de-dup rows
#      + collapse to sample_key × PFAS event table to avoid double-counting
# -------------------------

# Read from the consolidated XLSX (as you already do)
mil_res_raw  <- read_xlsx_clean(PATH_MIL_PASI_XLSX, sheet="All_Results_Long")
mil_risk_raw <- read_xlsx_clean(PATH_MIL_PASI_XLSX, sheet="All_Risk_Levels")
mil_geo_raw  <- read_xlsx_clean(PATH_MIL_PASI_XLSX, sheet="Geocode_Links")

# --- Geocode links (dedup)
mil_geo <- mil_geo_raw %>%
  transmute(
    location_code = str_squish(as.character(location_code)),
    location_base = str_squish(as.character(location_base)),
    installation_name = str_squish(as.character(installation_name)),
    installation_address = str_squish(as.character(installation_address)),
    prefix = str_squish(as.character(prefix))
  ) %>%
  distinct(location_code, .keep_all = TRUE)

# --- Risk levels: standardize report_file and remove duplicates
mil_risk <- mil_risk_raw %>%
  transmute(
    report_file = std_report_file(report_file),
    risk_level_type = str_squish(as.character(risk_level_type)),
    analyte = str_squish(as.character(analyte)),
    pfas = vapply(analyte, normalize_pfas_target, character(1)),
    unit_raw = standardize_unit_txt(unit),
    unit_std = case_when(
      str_detect(tolower(unit_raw), "mg") ~ "mg/kg",
      TRUE ~ "ng/L"
    ),
    threshold = extract_num(value)
  ) %>%
  filter(!is.na(pfas), is.finite(threshold)) %>%
  distinct(risk_level_type, pfas, unit_std, threshold)

risk_tap <- mil_risk %>% filter(str_detect(tolower(risk_level_type), "tapwater"))
risk_res <- mil_risk %>% filter(str_detect(tolower(risk_level_type), "residential"))
risk_ind <- mil_risk %>% filter(str_detect(tolower(risk_level_type), "industrial|commercial"))

write_csv(mil_risk, file.path(DIR_QC, "QC_Military_risk_levels_dedup.csv"))

# --- Build military long table with standardized report_file + event keys
mil_long_raw <- mil_res_raw %>%
  mutate(
    report_file = std_report_file(report_file),
    location = str_squish(as.character(location)),
    media = standardize_media(media),
    sample_id = str_squish(as.character(sample_id)),
    sample_date = parse_excel_date(sample_date),
    analyte = str_squish(as.character(analyte)),
    pfas = vapply(analyte, normalize_pfas_target, character(1)),
    qualifier = str_squish(as.character(qualifier)),
    detected = detected_from_qualifier(qualifier),
    unit_raw = standardize_unit_txt(unit),
    unit_std = case_when(
      str_detect(tolower(unit_raw), "mg") ~ "mg/kg",
      TRUE ~ "ng/L"
    ),
    value_num = extract_num(result),
    value_std = case_when(
      unit_std == "ng/L" ~ to_ngL(value_num, unit_raw),
      TRUE ~ value_num
    ),
    # include media in key to be safe
    sample_key = paste(report_file, location, media, sample_id, as.character(sample_date), sep="|")
  ) %>%
  left_join(mil_geo, by=c("location"="location_code")) %>%
  mutate(installation = coalesce(installation_name, prefix, "Unknown installation")) %>%
  filter(!is.na(sample_date), sample_date <= END_DATE, !is.na(pfas), is.finite(value_std))

# --- Remove exact duplicate rows (common when the same PDF appears multiple times)
mil_long <- mil_long_raw %>%
  distinct()

# QC: how many rows removed?
qc_mil_dedup <- tibble::tibble(
  rows_before = nrow(mil_long_raw),
  rows_after  = nrow(mil_long),
  rows_removed = nrow(mil_long_raw) - nrow(mil_long)
)
write_csv(qc_mil_dedup, file.path(DIR_QC, "QC_Military_results_dedup_summary.csv"))

# Save cleaned long table (deduplicated)
write_csv(mil_long, file.path(DIR_SUP_T, "TableS_Military_PASI_results_long_CLEAN.csv"))

# --- Collapse to event-PFAS table (one row per sample_key × PFAS)
# This avoids double-counting if the same PFAS appears multiple times for one sample
mil_pfas_event <- mil_long %>%
  group_by(sample_key, installation, media, location, pfas, unit_std) %>%
  summarise(
    detected = any(detected, na.rm=TRUE),
    value_std = safe_max(value_std[detected]),
    .groups="drop"
  )

# Summary: tested samples + detected samples + max among detects
tab_mil_summary <- mil_pfas_event %>%
  group_by(installation, media, pfas, unit_std) %>%
  summarise(
    `Samples tested (n)` = n_distinct(sample_key),
    `Samples detected (n)` = n_distinct(sample_key[detected]),
    `% detected` = round(100 * `Samples detected (n)` / pmax(`Samples tested (n)`, 1L), 1),
    `Max (detected)` = safe_max(value_std),
    .groups="drop"
  ) %>%
  mutate(PFAS = recode(pfas, !!!PFAS_LABEL, .default=pfas)) %>%
  select(Installation=installation, Media=media, PFAS, Unit=unit_std,
         `Samples tested (n)`, `Samples detected (n)`, `% detected`, `Max (detected)`) %>%
  arrange(Installation, Media, PFAS)

write_csv(tab_mil_summary, file.path(DIR_SUP_T, "TableS_Military_PASI_detection_summary_by_installation_media.csv"))

# Exceedance summaries vs DoD/OSD risk screening levels (tapwater/soil)
mil_gw_exceed <- mil_pfas_event %>%
  filter(media == "Groundwater", unit_std == "ng/L") %>%
  left_join(risk_tap, by=c("pfas","unit_std")) %>%
  mutate(exceed_tap = detected & is.finite(threshold) & is.finite(value_std) & value_std > threshold) %>%
  group_by(installation, pfas) %>%
  summarise(
    `Samples tested (n)` = n_distinct(sample_key),
    `Samples detected (n)` = n_distinct(sample_key[detected]),
    `Samples > OSD tapwater RSL (n)` = n_distinct(sample_key[exceed_tap]),
    `OSD tapwater RSL` = safe_max(threshold),
    `Max (detected)` = safe_max(value_std),
    .groups="drop"
  ) %>%
  mutate(PFAS = recode(pfas, !!!PFAS_LABEL, .default=pfas)) %>%
  arrange(installation, PFAS)

write_csv(mil_gw_exceed, file.path(DIR_SUP_T, "TableS_Military_PASI_groundwater_exceed_OSD_tapwater_RSL.csv"))

mil_soil_exceed <- mil_pfas_event %>%
  filter(media %in% c("Soil","Sediment"), unit_std == "mg/kg") %>%
  left_join(risk_res %>% rename(thr_res = threshold), by=c("pfas","unit_std")) %>%
  left_join(risk_ind %>% rename(thr_ind = threshold), by=c("pfas","unit_std")) %>%
  mutate(
    exceed_res = detected & is.finite(thr_res) & is.finite(value_std) & value_std > thr_res,
    exceed_ind = detected & is.finite(thr_ind) & is.finite(value_std) & value_std > thr_ind
  ) %>%
  group_by(installation, media, pfas) %>%
  summarise(
    `Samples tested (n)` = n_distinct(sample_key),
    `Samples detected (n)` = n_distinct(sample_key[detected]),
    `Samples > OSD residential RSL (n)` = n_distinct(sample_key[exceed_res]),
    `Samples > OSD ind/comm RSL (n)` = n_distinct(sample_key[exceed_ind]),
    `OSD residential RSL` = safe_max(thr_res),
    `OSD ind/comm RSL` = safe_max(thr_ind),
    `Max (detected)` = safe_max(value_std),
    .groups="drop"
  ) %>%
  mutate(PFAS = recode(pfas, !!!PFAS_LABEL, .default=pfas)) %>%
  arrange(installation, media, PFAS)

write_csv(mil_soil_exceed, file.path(DIR_SUP_T, "TableS_Military_PASI_soil_sediment_exceed_OSD_RSL.csv"))

# EPA MCL exceedances for PFOA/PFOS in PASI groundwater (4 ng/L)
mil_gw_mcl <- mil_pfas_event %>%
  filter(media=="Groundwater", unit_std=="ng/L", pfas %in% c("PFOA","PFOS")) %>%
  mutate(exceed_mcl = detected & is.finite(value_std) & value_std > 4) %>%
  group_by(installation, pfas) %>%
  summarise(
    `Samples tested (n)` = n_distinct(sample_key),
    `Samples detected (n)` = n_distinct(sample_key[detected]),
    `Samples > EPA MCL 4 ng/L (n)` = n_distinct(sample_key[exceed_mcl]),
    `Max (detected)` = safe_max(value_std),
    .groups="drop"
  ) %>%
  mutate(PFAS = recode(pfas, !!!PFAS_LABEL, .default=pfas)) %>%
  arrange(installation, PFAS)

write_csv(mil_gw_mcl, file.path(DIR_SUP_T, "TableS_Military_PASI_groundwater_exceed_EPA_MCL4.csv"))

# -------------------------
# FIXED: Military PASI groundwater maxima table (one row per installation; PFAS as columns)
# -------------------------

# 1) Clean/dedup + stable sample key (if not already done)
mil_gw_ngL <- mil_long %>%
  mutate(
    report_file_std = std_report_file(report_file),
    sample_key_std  = paste(report_file_std, location, media, sample_id, as.character(sample_date), sep="|")
  ) %>%
  filter(media == "Groundwater", pfas != "HI") %>%
  distinct(installation, report_file_std, location, media, sample_id, sample_date,
           pfas, unit_std, detected, value_std, sample_key_std, .keep_all = TRUE) %>%
  mutate(
    unit_std = if_else(is.na(unit_std) | unit_std=="", "ng/L", unit_std),
    value_ngL = case_when(
      unit_std == "ng/L" ~ value_std,
      unit_std %in% c("ug/L","µg/L","ugl","ug/l") ~ value_std * 1000,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(is.finite(value_ngL))

# 2) Sampling period + field samples (n)
mil_gw_n <- mil_gw_ngL %>%
  distinct(installation, sample_key_std, sample_date) %>%
  group_by(installation) %>%
  summarise(
    `Sampling period` = format_date_range(min(sample_date, na.rm=TRUE), max(sample_date, na.rm=TRUE)),
    `Field samples (n)` = n_distinct(sample_key_std),
    .groups="drop"
  )

# 3) Maxima by installation × PFAS (detected only)
mil_gw_max_long <- mil_gw_ngL %>%
  filter(detected == TRUE) %>%
  group_by(installation, pfas) %>%
  summarise(max_ngL = safe_max(value_ngL), .groups="drop") %>%
  mutate(pfas_pretty = recode(pfas, !!!PFAS_LABEL, .default = pfas))

# 4) Pivot to WIDE: one row per installation
mil_gw_max_wide <- mil_gw_max_long %>%
  tidyr::pivot_wider(
    id_cols = installation,                 # <-- critical: one row per installation
    names_from = pfas_pretty,
    values_from = max_ngL,
    names_glue = "Max {pfas_pretty} (ng/L)"
  )

# 5) Final Table
tab_mil_gw_maxima <- mil_gw_n %>%
  left_join(mil_gw_max_wide, by="installation") %>%
  arrange(installation) %>%
  rename(Installation = installation)

write_csv(
  tab_mil_gw_maxima,
  file.path(DIR_SUP_T, "TableS_MilitaryPASI_Groundwater_maxima_by_installation_DYNAMICPFAS.csv")
)

# 1) confirm event counts match
mil_gw_ngL %>% distinct(installation, sample_key_std) %>% count(installation)

# 2) confirm each max equals the maximum in the raw detected rows
mil_gw_ngL %>% filter(detected, pfas=="PFOS") %>%
  group_by(installation) %>% summarise(mx=max(value_ngL, na.rm=TRUE))


mil_long %>%
  filter(media == "Groundwater", pfas != "HI") %>%
  count(pfas, unit_std, sort = TRUE)

mil_gw_ngL %>%
  filter(detected, pfas != "HI") %>%
  count(pfas, sort = TRUE)

# ---- B) JBPHH groundwater + coordinates
jb_loc_raw <- read_xlsx_clean(PATH_JBPHH_LOC_XLSX)
jb_gw_raw  <- read_xlsx_clean(PATH_JBPHH_GW_XLSX)

# Parse coordinate strings like: 21°22'28.7"N 157°53'44.7"W
# Also supports decimal pairs "21.37, -157.89" as fallback.
parse_dms_latlon <- function(x) {
  x <- str_squish(as.character(x))
  
  # 1) DMS pattern
  m <- str_match(
    x,
    "(\\d{1,3})\\D+(\\d{1,2})\\D+(\\d{1,2}(?:\\.\\d+)?)\\D*([NS])\\s+(\\d{1,3})\\D+(\\d{1,2})\\D+(\\d{1,2}(?:\\.\\d+)?)\\D*([EW])"
  )
  
  lat <- suppressWarnings(as.numeric(m[,2]) + as.numeric(m[,3])/60 + as.numeric(m[,4])/3600)
  lon <- suppressWarnings(as.numeric(m[,6]) + as.numeric(m[,7])/60 + as.numeric(m[,8])/3600)
  lat[m[,5] == "S"] <- -lat[m[,5] == "S"]
  lon[m[,9] == "W"] <- -lon[m[,9] == "W"]
  
  out <- tibble(lat=lat, lon=lon)
  
  # 2) decimal fallback for rows where DMS failed
  need <- !is.finite(out$lat) | !is.finite(out$lon)
  if (any(need)) {
    dec <- str_match(x[need], "(-?\\d{1,2}\\.\\d+)\\s*,\\s*(-?\\d{1,3}\\.\\d+)")
    lat2 <- suppressWarnings(as.numeric(dec[,2]))
    lon2 <- suppressWarnings(as.numeric(dec[,3]))
    out$lat[need] <- lat2
    out$lon[need] <- lon2
  }
  
  out
}

jb_loc <- jb_loc_raw %>%
  transmute(
    location_id = str_squish(as.character(location_id)),
    n_samples_location = suppressWarnings(as.integer(samples)),
    location_txt = str_squish(as.character(location))
  ) %>%
  bind_cols(parse_dms_latlon(.$location_txt)) %>%
  distinct(location_id, .keep_all=TRUE)

jb_gw <- jb_gw_raw %>%
  transmute(
    location_id = str_squish(as.character(location_id)),
    sample_date = parse_excel_date(sampling_date),
    analyte = str_squish(as.character(analyte_name)),
    pfas = vapply(analyte, normalize_pfas_target, character(1)),
    unit_raw = standardize_unit_txt(units),
    # JBPHH file uses PPT; for water, 1 ppt ≈ 1 ng/L
    unit_std = "ng/L",
    value_std = extract_num(validated_results),
    screening_level = extract_num(screening_level),
    result_txt = trim_upper(results)
  ) %>%
  mutate(
    detected = result_txt %in% c("DETECTION","DETECTED","POSITIVE","YES","Y") |
      (is.finite(value_std) & value_std > 0),
    exceed_screen = detected & is.finite(screening_level) & value_std > screening_level,
    exceed_mcl4 = detected & pfas %in% c("PFOA","PFOS") & is.finite(value_std) & value_std > 4,
    sample_key = paste(location_id, as.character(sample_date), sep="|"),
    month = lubridate::floor_date(sample_date, "month")
  ) %>%
  filter(!is.na(sample_date), sample_date <= END_DATE, !is.na(pfas), is.finite(value_std)) %>%
  left_join(jb_loc, by="location_id")

write_csv(jb_gw, file.path(DIR_SUP_T, "TableS_JBPHH_groundwater_results_long_CLEAN.csv"))

# -------------------------
# JBPHH descriptive table (Table 1-style): per location × PFAS
# -------------------------

# Keep only PFAS targets (drops any non-PFAS analytes that might be present)
jb_gw2 <- jb_gw %>%
  mutate(pfas_target = is_pfas_target(analyte)) %>%
  filter(pfas_target) %>%
  distinct()  # remove exact duplicates if any

# PFAS-tested events per location (denominator)
jb_tested_n <- jb_gw2 %>%
  distinct(location_id, sample_key) %>%
  group_by(location_id) %>%
  summarise(`PFAS-tested events (n)` = n_distinct(sample_key), .groups="drop")

# Event-PFAS table (one row per sample_key × PFAS)
jb_pfas_event <- jb_gw2 %>%
  group_by(location_id, sample_key, month, pfas, unit_std) %>%
  summarise(
    detected = any(detected, na.rm=TRUE),
    value_std = safe_max(value_std[detected]),
    .groups="drop"
  )

# PFAS-positive events + distribution among detects (PFAS-specific)
jb_pfas_stats <- jb_pfas_event %>%
  filter(detected) %>%
  group_by(location_id, pfas, unit_std) %>%
  summarise(
    `PFAS-positive events (n)` = n_distinct(sample_key),
    Median = safe_q(value_std, 0.50),
    `95th percentile` = safe_q(value_std, 0.95),
    Maximum = safe_max(value_std),
    .groups="drop"
  )

# Exceedances (PFOA/PFOS MCL=4 ng/L; reuse your BENCH table)
jb_exceed <- jb_pfas_event %>%
  inner_join(BENCH, by="pfas") %>%
  mutate(exceed = detected & is.finite(value_std) & value_std > benchmark_value) %>%
  group_by(location_id, pfas) %>%
  summarise(`Events > benchmark (n)` = sum(exceed, na.rm=TRUE), .groups="drop")

# Final JBPHH Table 1-style
tab_jb_table1like <- jb_pfas_stats %>%
  left_join(jb_tested_n, by="location_id") %>%
  mutate(
    `% positive among tested` = round(
      100 * `PFAS-positive events (n)` / pmax(`PFAS-tested events (n)`, 1L), 1
    )
  ) %>%
  left_join(jb_exceed, by=c("location_id","pfas")) %>%
  mutate(`Events > benchmark (n)` = if_else(
    pfas %in% BENCH$pfas,
    coalesce(`Events > benchmark (n)`, 0L),
    NA_integer_
  )) %>%
  transmute(
    Location = location_id,
    PFAS = recode(pfas, !!!PFAS_LABEL, .default = pfas),
    `PFAS-tested events (n)`,
    `PFAS-positive events (n)`,
    `% positive among tested`,
    Median,
    `95th percentile`,
    Maximum,
    `Events > benchmark (n)`
  ) %>%
  arrange(Location, PFAS)

# Write as supplemental (move to main_tables if you want it as main)
write_csv(tab_jb_table1like, file.path(DIR_SUP_T, "TableS_JBPHH_Table1_like_by_location_PFAS.csv"))


tab_jb_by_loc <- jb_gw %>%
  group_by(location_id) %>%
  summarise(
    lat = first(lat),
    lon = first(lon),
    `Sampling period` = format_date_range(min(sample_date, na.rm=TRUE), max(sample_date, na.rm=TRUE)),
    `Samples (dates) (n)` = n_distinct(sample_date),
    `Detections (rows) (n)` = sum(detected, na.rm=TRUE),
    `Any > screening level` = if_else(any(exceed_screen, na.rm=TRUE), "Yes", "No"),
    `Any PFOA/PFOS > 4 ng/L` = if_else(any(exceed_mcl4, na.rm=TRUE), "Yes", "No"),
    .groups="drop"
  ) %>%
  arrange(location_id)

tab_jb_by_loc <- tab_jb_by_loc %>%
  rename(`Detected analyte results (rows) (n)` = `Detections (rows) (n)`)

write_csv(tab_jb_by_loc, file.path(DIR_SUP_T, "TableS_JBPHH_groundwater_summary_by_location.csv"))

tab_jb_keypfas <- jb_gw %>%
  filter(detected) %>%
  group_by(pfas) %>%
  summarise(
    `Locations with detection (n)` = n_distinct(location_id),
    `Max (ng/L)` = safe_max(value_std),
    .groups="drop"
  ) %>%
  mutate(PFAS = recode(pfas, !!!PFAS_LABEL, .default=pfas)) %>%
  select(PFAS, `Locations with detection (n)`, `Max (ng/L)`) %>%
  arrange(desc(`Max (ng/L)`))

write_csv(tab_jb_keypfas, file.path(DIR_SUP_T, "TableS_JBPHH_groundwater_keyPFAS_maxima.csv"))

# ---- FIXED FIGURE: JBPHH map (bbox + background + coastline fallback)
SHOW_JBPHH_LABELS <- FALSE

jb_pts <- jb_gw %>%
  filter(detected, is.finite(lat), is.finite(lon)) %>%
  group_by(location_id) %>%
  summarise(lat=first(lat), lon=first(lon), max_ngL=safe_max(value_std), .groups="drop") %>%
  filter(is.finite(max_ngL))

if (nrow(jb_pts) > 0) {
  
  coast <- rnaturalearth::ne_coastline(scale="large", returnclass="sf") %>% st_transform(4326)
  jb_sf <- st_as_sf(jb_pts, coords=c("lon","lat"), crs=4326)
  
  bb <- bbox_expand_minpad(jb_pts$lon, jb_pts$lat, pad=0.35, min_pad_deg=0.03)
  coast_crop <- tryCatch(
    st_crop(coast, st_bbox(bb, crs=st_crs(4326))),
    error = function(e) coast
  )
  
  # If crop yields nothing, force an Oahu context window
  if (!inherits(coast_crop, "sf") || nrow(coast_crop) == 0) {
    bb <- c(xmin=-158.4, xmax=-157.5, ymin=21.1, ymax=21.8)
    coast_crop <- st_crop(coast, st_bbox(bb, crs=st_crs(4326)))
  }
  
  p_jb <- ggplot() +
    geom_sf(data=coast_crop, color="grey70", linewidth=0.35) +
    geom_sf(data=jb_sf, aes(fill=max_ngL),
            shape=21, color="black", size=3.0, stroke=0.9, alpha=0.95) +
    { if (SHOW_JBPHH_LABELS)
      geom_text(data=jb_pts, aes(x=lon, y=lat, label=location_id),
                size=3, vjust=-1, color="grey20")
      else NULL } +
    coord_sf(xlim=c(bb["xmin"], bb["xmax"]), ylim=c(bb["ymin"], bb["ymax"]), expand=FALSE) +
    theme_void(base_size=11) +
    labs(fill="Max PFAS (ng/L)") +
    theme(
      legend.position="bottom",
      plot.background  = element_rect(fill="white", color=NA),
      panel.background = element_rect(fill="white", color=NA)
    )
  
  ggsave(
    file.path(DIR_SUP_F, "FigureS_JBPHH_groundwater_locations_maxPFAS.png"),
    p_jb, width=7.8, height=5.4, dpi=300, bg="white"
  )
}



# -------------------------
# 13_JBPHH) Trend model (Supplement): JBPHH PFAS positivity over time
#           (same structure as BWS model, but events are JBPHH samples)
# -------------------------

KEY_PFAS_FOR_MODEL <- c("PFOA","PFOS","PFHXS","PFNA","HFPO-DA")
RUN_PFAS_SPECIFIC_TRENDS_JBPHH <- TRUE

# --- Read JBPHH data
jb_loc_raw <- read_xlsx_clean(PATH_JBPHH_LOC_XLSX)
jb_gw_raw  <- read_xlsx_clean(PATH_JBPHH_GW_XLSX)

# Parse coordinate strings like: 21°22'28.7"N 157°53'44.7"W
# (and supports decimal "21.37, -157.89" fallback)
parse_dms_latlon <- function(x) {
  x <- str_squish(as.character(x))
  
  m <- str_match(
    x,
    "(\\d{1,3})\\D+(\\d{1,2})\\D+(\\d{1,2}(?:\\.\\d+)?)\\D*([NS])\\s+(\\d{1,3})\\D+(\\d{1,2})\\D+(\\d{1,2}(?:\\.\\d+)?)\\D*([EW])"
  )
  
  lat <- suppressWarnings(as.numeric(m[,2]) + as.numeric(m[,3])/60 + as.numeric(m[,4])/3600)
  lon <- suppressWarnings(as.numeric(m[,6]) + as.numeric(m[,7])/60 + as.numeric(m[,8])/3600)
  lat[m[,5] == "S"] <- -lat[m[,5] == "S"]
  lon[m[,9] == "W"] <- -lon[m[,9] == "W"]
  
  out <- tibble(lat=lat, lon=lon)
  
  need <- !is.finite(out$lat) | !is.finite(out$lon)
  if (any(need)) {
    dec <- str_match(x[need], "(-?\\d{1,2}\\.\\d+)\\s*,\\s*(-?\\d{1,3}\\.\\d+)")
    out$lat[need] <- suppressWarnings(as.numeric(dec[,2]))
    out$lon[need] <- suppressWarnings(as.numeric(dec[,3]))
  }
  out
}

jb_loc <- jb_loc_raw %>%
  transmute(
    location_id = str_squish(as.character(location_id)),
    n_samples_location = suppressWarnings(as.integer(samples)),
    location_txt = str_squish(as.character(location))
  ) %>%
  bind_cols(parse_dms_latlon(.$location_txt)) %>%
  distinct(location_id, .keep_all = TRUE)

# JBPHH results: treat "ppt" as ng/L for water (1 ppt ~ 1 ng/L)
jb_gw <- jb_gw_raw %>%
  transmute(
    location_id = str_squish(as.character(location_id)),
    sample_date = parse_excel_date(sampling_date),
    analyte = str_squish(as.character(analyte_name)),
    pfas = vapply(analyte, normalize_pfas_target, character(1)),
    unit_raw = standardize_unit_txt(units),
    unit_std = "ng/L",
    value_std = extract_num(validated_results),
    screening_level = extract_num(screening_level),
    result_txt = trim_upper(results)
  ) %>%
  mutate(
    detected = result_txt %in% c("DETECTION","DETECTED","POSITIVE","YES","Y") |
      (is.finite(value_std) & value_std > 0),
    sample_key = paste(location_id, as.character(sample_date), sep="|"),
    month = lubridate::floor_date(sample_date, "month")
  ) %>%
  filter(!is.na(sample_date), sample_date <= END_DATE, !is.na(pfas), is.finite(value_std)) %>%
  left_join(jb_loc, by="location_id")

# --- Define JBPHH "PFAS-tested events" (denominator)
# Event exists if the dataset has any PFAS analyte row for that sample_key
jb_pfas_tested_events <- jb_gw %>%
  distinct(sample_key, location_id, month) %>%
  filter(!is.na(sample_key), !is.na(month)) %>%
  mutate(pfas_tested = TRUE)

# --- Define JBPHH "PFAS-positive event" outcome: any KEY PFAS detected in that event
jb_pos_event <- jb_gw %>%
  filter(pfas %in% KEY_PFAS_FOR_MODEL) %>%
  group_by(sample_key) %>%
  summarise(pfas_pos_event = any(detected, na.rm=TRUE), .groups="drop")

jb_events_model <- jb_pfas_tested_events %>%
  left_join(jb_pos_event, by="sample_key") %>%
  mutate(pfas_pos_event = coalesce(pfas_pos_event, FALSE))

# --- Aggregate to location-month counts
jb_loc_month <- jb_events_model %>%
  group_by(location_id, month) %>%
  summarise(
    n_events_total = n_distinct(sample_key),
    n_pfas_pos_events = sum(pfas_pos_event, na.rm=TRUE),
    .groups="drop"
  ) %>%
  filter(!is.na(month), n_events_total > 0)

# Robust monthly time index (handles gaps)
min_month <- min(jb_loc_month$month, na.rm=TRUE)

jb_loc_month <- jb_loc_month %>%
  mutate(
    ym  = lubridate::year(month) * 12L + lubridate::month(month),
    ym0 = lubridate::year(min_month) * 12L + lubridate::month(min_month),
    t   = ym - ym0
  ) %>%
  arrange(month)

# Keep locations with >=6 months and outcome variation
jb_loc_month_model <- jb_loc_month %>%
  group_by(location_id) %>%
  filter(n() >= 6) %>%
  mutate(
    any_pos = any(n_pfas_pos_events > 0),
    any_neg = any(n_pfas_pos_events < n_events_total)
  ) %>%
  filter(any_pos & any_neg) %>%
  ungroup() %>%
  select(-any_pos, -any_neg)

write_csv(jb_loc_month_model, file.path(DIR_QC, "QC_model_input_JBPHH_location_month_counts.csv"))

# --- Fit quasi-binomial GLM with location fixed effects
jb_trend_out <- file.path(DIR_SUP_T, "TableS_MODEL_JBPHH_PFASpos_trend.csv")

if (nrow(jb_loc_month_model) < 1) {
  
  warning("JBPHH trend model skipped: need >=6 months AND outcome variation per location.")
  # write an empty “note” file so you see it in outputs
  write_csv(
    tibble::tibble(note="JBPHH trend model skipped: insufficient months/variation."),
    jb_trend_out
  )
  
} else {
  
  fit_jb <- glm(
    cbind(n_pfas_pos_events, n_events_total - n_pfas_pos_events) ~ t + location_id,
    family = quasibinomial(),
    data = jb_loc_month_model
  )
  
  smry <- summary(fit_jb)$coefficients
  beta <- smry["t","Estimate"]
  se   <- smry["t","Std. Error"]
  pval <- smry["t","Pr(>|t|)"]
  
  tab_jb_trend <- tibble::tibble(
    model = "Quasi-binomial (location fixed effects)",
    outcome = paste0("PFAS-positive event (any of: ", paste(KEY_PFAS_FOR_MODEL, collapse=", "), ")"),
    OR_per_month = exp(beta),
    CI95_low = exp(beta - 1.96*se),
    CI95_high = exp(beta + 1.96*se),
    p_value = pval,
    n_locations = n_distinct(jb_loc_month_model$location_id),
    n_loc_month = nrow(jb_loc_month_model),
    n_events_total = sum(jb_loc_month_model$n_events_total),
    n_pfas_pos_events = sum(jb_loc_month_model$n_pfas_pos_events)
  )
  
  write_csv(tab_jb_trend, jb_trend_out)
  
  # --- OPTIONAL: PFAS-specific trends (same denominator, one PFAS at a time)
  if (isTRUE(RUN_PFAS_SPECIFIC_TRENDS_JBPHH)) {
    
    fit_one_pfas <- function(pfas_one, min_month_ref) {
      
      pos_one <- jb_gw %>%
        filter(pfas == pfas_one) %>%
        group_by(sample_key) %>%
        summarise(pos = any(detected, na.rm=TRUE), .groups="drop")
      
      ev_one <- jb_pfas_tested_events %>%
        left_join(pos_one, by="sample_key") %>%
        mutate(pos = coalesce(pos, FALSE))
      
      lm_one <- ev_one %>%
        group_by(location_id, month) %>%
        summarise(
          n_total = n_distinct(sample_key),
          n_pos = sum(pos, na.rm=TRUE),
          .groups="drop"
        ) %>%
        filter(!is.na(month), n_total > 0) %>%
        mutate(
          ym  = lubridate::year(month) * 12L + lubridate::month(month),
          ym0 = lubridate::year(min_month_ref) * 12L + lubridate::month(min_month_ref),
          t   = ym - ym0
        )
      
      lm_one2 <- lm_one %>%
        group_by(location_id) %>%
        filter(n() >= 6) %>%
        mutate(
          any_pos = any(n_pos > 0),
          any_neg = any(n_pos < n_total)
        ) %>%
        filter(any_pos & any_neg) %>%
        ungroup() %>%
        select(-any_pos, -any_neg)
      
      if (nrow(lm_one2) < 1) return(NULL)
      
      fit <- glm(
        cbind(n_pos, n_total - n_pos) ~ t + location_id,
        family = quasibinomial(),
        data = lm_one2
      )
      
      s <- summary(fit)$coefficients
      b <- s["t","Estimate"]; se <- s["t","Std. Error"]; p <- s["t","Pr(>|t|)"]
      
      tibble::tibble(
        PFAS = recode(pfas_one, !!!PFAS_LABEL, .default = pfas_one),
        OR_per_month = exp(b),
        CI95_low = exp(b - 1.96*se),
        CI95_high = exp(b + 1.96*se),
        p_value = p,
        n_locations = n_distinct(lm_one2$location_id),
        n_loc_month = nrow(lm_one2),
        n_events_total = sum(lm_one2$n_total),
        n_pos_events = sum(lm_one2$n_pos)
      )
    }
    
    tab_jb_by_pfas <- purrr::map_dfr(
      KEY_PFAS_FOR_MODEL,
      ~ fit_one_pfas(.x, min_month_ref = min_month)
    )
    
    if (nrow(tab_jb_by_pfas) > 0) {
      write_csv(tab_jb_by_pfas, file.path(DIR_SUP_T, "TableS_MODEL_JBPHH_PFASpos_trend_by_PFAS.csv"))
    }
  }
}

# Print the main trend result (if created)
if (file.exists(jb_trend_out)) readr::read_csv(jb_trend_out, show_col_types = FALSE)

# -------------------------
# 14) Session info + done
# -------------------------
sink(file.path(DIR_QC, "sessionInfo.txt"))
print(sessionInfo())
sink()

message("DONE. Outputs in: ", OUT_DIR)