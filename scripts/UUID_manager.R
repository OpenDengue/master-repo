rm(list = ls())
library(readxl)
library(countrycode)
library(dplyr)
library(data.table)
library(tidyr)
library(lubridate)

# Paths (dev_path, git_path, dropbox_path) come from the shared release
# settings in OpenDengue-Dev.
source(file.path(
  Sys.getenv("OD_ROOT", "C:/Users/AhyoungLim/Dropbox/WORK/OpenDengue/"),
  "OpenDengue-Dev/release_config.R"
))
today <- gsub("-", "_", Sys.Date())
release <- FALSE # TRUE only for the final run: files get the version name, source files are copied and renamed
release_run <- release # the merge scripts sourced below set `release` again; it is restored after them

# load in previous version datasets
source(paste0(dev_path, "scripts/common/OD_data_merge_V1.1.R"))
source(paste0(dev_path, "scripts/common/OD_data_merge_V1.3.R"))

# OD_data_merge_V1.4.R makes objects with the same names as
# OD_data_merge_V1.3.R (f3, data_v1_3, f3_cdf), so the V1.3 objects are added
# to the filing DB (m), the data and the case definitions (cdf) before it is
# sourced. The V1.4 objects are added below, as the V1.3 objects were before.
m <- rbind(m, f3)
data <- rbind(data, data_v1_3)
cdf <- rbind(cdf, f3_cdf)
rm(f3, data_v1_3, f3_cdf)

# new data of this release; also makes `adhoc_new` (ad hoc records with a new
# UUID, added to the master DB below)
source(paste0(dev_path, "scripts/common/OD_data_merge_V1.4.R"))
release <- release_run
rm(release_run)

# merge filing DBs ----------
m <- rbind(m, f3)

# update serial id for Mexico
m$serial_id[grepl("Mexico_2007", m$standard_filename)] <- as.numeric(sub(
  ".*EW(\\d+).*",
  "\\1",
  m$standard_filename[grepl("Mexico_2007", m$standard_filename)]
))

# !!!! check if any duplicated file records
m %>%
  group_by(standard_filename, metadata_description, metadata_url) %>%
  tally() %>%
  filter(n > 1)

m %>%
  group_by(standard_filename) %>%
  tally() %>%
  filter(n > 1)

# check filename extensions
summary(grepl("\\.[^.]+$", m$standard_filename)) # should be all TRUE
m$standard_filename[grepl("\\.[^.]+$", m$standard_filename) == FALSE]

rm(f3)

# merge datasets ----------

data <- rbind(data, data_v1_3)

rm(data_v1_3)

# remove data before the UUIDs are given (added in V1.4) --------------------
# Done here, before the released flag is set below, so that a source whose
# rows are all removed is not released (no UUID without data in the source
# data). Rules that remove only some rows of a source are applied later, on
# the master DB ("remove records of earlier releases with known errors").

# 1. countries left out of every release (release_protocol/excluded_countries.csv,
#    read in release_config.R), from all sources, including the ad hoc records
#    of the gap-filling project with a new UUID (adhoc_new)
data_iso3 <- country_iso3(data$adm_0_name)
print(table(data_iso3[data_iso3 %in% excluded_iso3])) # rows removed by country
data <- data[!(data_iso3 %in% excluded_iso3), ]
adhoc_iso3 <- country_iso3(adhoc_new$adm_0_name)
print(table(adhoc_iso3[adhoc_iso3 %in% excluded_iso3])) # ad hoc rows removed by country
adhoc_new <- adhoc_new[!(adhoc_iso3 %in% excluded_iso3), ]
rm(data_iso3, adhoc_iso3)

# 2. rows of earlier releases (raw_data V1_0, V1_1, V1_3) replaced or found
#    wrong. Sources are found by their V1.3.1 UUID in the filing DB of the
#    previous release, then matched on standard_filename or UUID_old.
f_prev <- read_xlsx(paste0(dev_path, "archive/filingDB_allV_", prev_version, ".xlsx"))
files_of <- function(pattern) {
  x <- f_prev[!is.na(f_prev$UUID) & grepl(pattern, f_prev$UUID), ]
  list(sf = na.omit(x$standard_filename), uo = na.omit(x$UUID_old))
}
in_source <- function(src) {
  (!is.na(data$standard_filename) & data$standard_filename %in% src$sf) |
    (!is.na(data$UUID_old) & data$UUID_old %in% src$uo)
}
old_release <- grepl("^V1_[013]_", data$raw_data)
cty <- toupper(data$adm_0_name)
sd <- as.character(data$calendar_start_date)
ed <- as.character(data$calendar_end_date)
# Sources downloaded again (rule of OpenDengue-Dev/release_protocol/RELEASE.md
# step 3.1a): rows of earlier releases whose place and period are in the V1.4
# download are removed; rows in keep_previous (OD_data_merge_V1.4.R) are kept.
# Places and periods missing from the new download keep the earlier rows.
up_place <- function(x) toupper(trimws(stringi::stri_trans_general(ifelse(is.na(x), "", x), "Latin-ASCII")))
epi <- lubridate::epiyear(as.Date(sd) + 3)
national <- is.na(data$adm_1_name) | data$adm_1_name == ""
new_paho <- data$raw_data %in% paste0(version_file, "_paho_for_opendengue_", version_file, ".csv")
new_who <- data$raw_data %in% paste0(version_file, "_", who_file)
new_pan <- grepl("^PAHO_subnational_Panama_", data$standard_filename) & !old_release
stopifnot(any(new_paho), any(new_who), any(new_pan))
who_row_key <- paste(cty, up_place(data$adm_1_name), sd, ed)
pan_key <- paste(up_place(data$adm_1_name), epi)
old_pan <- in_source(files_of("^WHOPAHO-PAN-")) & old_release
cat("Panama PAHO subnational place-years of the earlier release not in the new download (kept):
")
print(unique(data.frame(adm_1_name = data$adm_1_name, epi_year = epi)[old_pan & !pan_key %in% pan_key[new_pan], ]))
remove_early <- list(
  # PAHO subnational dashboard, Bolivia 2014-2022 (weekly, adm1) and Costa Rica
  # 2013-2018 (yearly, adm2): in the download used since V1.0, all counts of
  # 2013/2014-2018 were twice the counts the dashboard shows now; the national
  # PAHO weekly and annual series agree with the current values. Replaced by
  # the new download (PAHO_Bolivia_2014_2025_adm1_weekly.csv,
  # PAHO_CostaRica_2013_2025_adm2_yearly.csv, read in OD_data_merge_V1.4.R).
  bolivia_paho_subnational_2014_2022 = in_source(files_of("^WHOPAHO-BOL-")),
  costa_rica_paho_subnational_2013_2018 = in_source(files_of("^WHOPAHO-CRI-")),
  # PAHO subnational dashboard, Nicaragua 2004-2022 (weekly, adm1): the new
  # download (PAHO_Nicaragua_2004_2024_adm1_weekly.csv) has every place and
  # week with the same counts, except 23 weeks at the end of 2022 updated
  # later. Keeping both would give two identical rows for each place and week.
  nicaragua_paho_subnational_2004_2022 = in_source(files_of("^WHOPAHO-NIC-")),
  # PAHO subnational dashboard, Panama (weekly, adm1): place x epi-year in
  # the new download (PAHO_Panama_2018_2025_adm1_weekly.csv). Ngobe Bugle
  # 2018 has no rows in the new download, so the earlier rows stay;
  # keep_previous: epi-year 2021, all places
  panama_paho_subnational_redownloaded = old_pan & pan_key %in% pan_key[new_pan] &
    !in_keep_previous(data, "PAHO subnational"),
  # Taiwan daily data: the V1.1 download (Taiwan_Dengue_Daily_EN.csv) is
  # covered by the V1.3 download of the same source
  # (Taiwan_Dengue_Daily_EN_2025.csv); in V1.3.1 the V1.1 file was marked
  # "N (dup)" by hand and its rows were removed as duplicates
  taiwan_v1_1_replaced_by_v1_3 = in_source(list(sf = "Taiwan_Dengue_Daily_EN.csv",
                                                uo = files_of("^MOH-TWN-19982024-Y01-00$")$uo)),
  # PAHO weekly (national): country x epi-year in the new download
  # (paho_for_opendengue_V1_4.csv, reported, imputed and zero-filled weeks);
  # keep_previous: Uruguay 2016 and 2024, Dominica 2021, Panama 2015-2018
  paho_weekly_redownloaded = data$raw_data %in% c("V1_0_paho_for_opendengue.csv", "V1_3_paho_for_opendengue_V1_3.csv") &
    national & paste(cty, epi) %in% paste(cty, epi)[new_paho] & !in_keep_previous(data, "PAHO weekly"),
  # WHO Global + SEARO (V1.3 download who_for_opendengue.csv): rows with the
  # same place, start and end date in the new download; keep_previous: Lao PDR
  # 2024-01 and 02, Afghanistan 2024, Thailand 2017
  who_redownloaded = data$raw_data %in% "V1_3_who_for_opendengue.csv" &
    who_row_key %in% who_row_key[new_who] & !in_keep_previous(data, "WHO"),
  # Oman 2001-2017: all reported cases were travel-related (no local
  # transmission); the ad hoc records give 0 local cases. Rows with 0 cases are
  # kept: they already hold the right value, and the ad hoc record of such a
  # year is not added (same count as V1.3.1), so removing them would leave the
  # year empty (e.g. 2005)
  oman_2001_2017 = cty == "OMAN" & sd >= "2001-01-01" & ed <= "2017-12-31" &
    !in_source(files_of("^LITERATURE-OMN-2019-Y01-00$")) & data$dengue_total > 0,
  # Oman 2018: 33 cases in WHO_EMRO_2018.pdf are the 30 reported cases (mostly
  # travellers) plus 3 locally acquired cases; the ad hoc record of the same
  # report (3 local cases, same UUID, raw_data V1_4) is kept
  oman_2018 = cty == "OMAN" & sd >= "2018-01-01" & in_source(files_of("^WHOEMRO-ALL-2018-Y01-02$")),
  # Country sources downloaded again for V1.4: the new download replaces the
  # earlier release for the overlapping periods (rule of RELEASE.md step 3.1a;
  # compared in OpenDengue-Dev/scripts/common/audit_redownload.R, no flagged
  # value). The processed files of the new downloads cover these periods:
  #   Peru 2000-2023 (weekly, adm2) -> Peru_2000_2025_adm2_weekly.csv
  #     (2 province-weeks differ by 1 case; same total)
  #   Colombia 2022 (weekly, adm2) -> Colombia_2022_2024_adm2_weekly.csv
  #   Hong Kong January-March 2025 (monthly) -> HongKong_2025_adm0_monthly.csv
  #   France, Italy, Spain 2008-2023 (ECDC Atlas, yearly) ->
  #     Europe_2008_2024_adm0_yearly.csv
  peru_moh_2000_2023 = in_source(files_of("^MOH-PER-20002023-Y02-00$")),
  colombia_sivigila_2022 = in_source(files_of("^MOH-COL-2022-Y02-05$")),
  hong_kong_2025_jan_mar = in_source(files_of("^MOH-HKG-19942025-Y01-25$")),
  ecdc_atlas_2008_2023 = in_source(files_of("^MOH-Europe-20082023-Y01-00$"))
)
print(sapply(remove_early, function(x) sum(x & old_release, na.rm = TRUE))) # V1.3.1: 3901, 422, 17658, 484, 6095, (PAHO weekly), 22, 1, 30754, 12521, 3, 48
drop_early <- Reduce(`|`, remove_early) & old_release
drop_early[is.na(drop_early)] <- FALSE
data <- data[!drop_early, ]
rm(f_prev, files_of, in_source, old_release, cty, sd, ed, remove_early, drop_early,
   up_place, epi, national, new_paho, new_who, new_pan, who_row_key, pan_key, old_pan)

# list of unique std filenames/UUIDs that are included in the dataset:
# both standard filename and UUID available
s_n_all <- data %>% # 507
  filter(!is.na(standard_filename) & !is.na(UUID_old)) %>%
  select(standard_filename, UUID_old) %>%
  distinct()
nrow(s_n_all)

# only std filename available
s_sf_all <- data %>% # 609
  filter(is.na(UUID_old) & !is.na(standard_filename)) %>%
  select(standard_filename) %>%
  distinct()
nrow(s_sf_all)

# only uuid available
s_uuid_all <- data %>% # 90
  filter(is.na(standard_filename) & !is.na(UUID_old)) %>%
  select(UUID_old) %>%
  distinct()
nrow(s_uuid_all)

s_sf_all <- s_sf_all %>% # 607
  filter(!standard_filename %in% s_n_all$standard_filename)
nrow(s_sf_all)

s_uuid_all <- s_uuid_all %>% # 89
  filter(!UUID_old %in% s_n_all$UUID_old)
nrow(s_uuid_all)

s_uuid_all <- rbind(s_uuid_all, s_n_all[, c("UUID_old")])

nrow(s_sf_all) + nrow(s_uuid_all) # 1203 <- this should be equal to released == "Y" in source data


# source data ==============================================
# back to metadata, filter out source files that are not included in the release
m <- m %>%
  mutate(
    sf_released = ifelse(
      standard_filename %in% s_sf_all$standard_filename,
      "Y",
      "N"
    ),
    uuid_released = ifelse(UUID_old %in% s_uuid_all$UUID_old, "Y", "N")
  ) %>%
  mutate(
    released = ifelse(sf_released == "N" & uuid_released == "N", "N", "Y")
  ) %>%
  mutate(released = ifelse(country == "Brazil", "Y", released)) %>% # brazil adm2 data (V1.2 and V1.3) hasnt been incorporated yet
  mutate(released = ifelse(standard_filename == "dengue_explorer_all_countries.csv", "Y", released))

nrow(m[m$released == "Y", ]) -
  nrow(m[m$released == "Y" & m$country == "Brazil", ]) -
  nrow(m[m$released == "Y" & m$standard_filename == "dengue_explorer_all_countries.csv", ]) # 1203

rm(s_n_all, s_sf_all, s_uuid_all)

# get country name, source_cat
meta_r <- m %>%
  filter(released == "Y") %>%
  # trimming source_cat and year values
  mutate(
    source_cat = gsub("_", "", source_cat),
    year = gsub("_|-", "-", year),
    # some filing DBs write a span without separator ("20082023"): split it
    year = sub("^([0-9]{4})([0-9]{4})$", "\\1-\\2", year)
  ) %>%
  # if the 'year' spans multiple years, separate it into two columns
  separate(year, into = c("year", "year2"), sep = "-") %>%
  mutate(year2 = ifelse(is.na(year2), paste0(year), year2)) %>%
  # get iso country code
  mutate(
    iso3c = countrycode(country, origin = "country.name", destination = "iso3c")
  ) %>%
  mutate(iso3c = ifelse(is.na(iso3c), paste0(country), iso3c))

# serial_cat (W/M/Y): categorize publications based on their frequency of publication
# serial_cat_num: uniquely identify different types of publications within the same frequency category
## for example, weekly publications in Pakistan: `01` for IDSR, `02` for FELTP.
# serial_id: assign a unique identifier to each individual publication

meta_r <- meta_r %>%
  group_by(source_cat, iso3c) %>%
  mutate(
    num_types = n_distinct(metadata_description),
    serial_cat_num = match(metadata_description, unique(metadata_description))
  ) %>%
  ungroup()

# serial_id
meta_r <- meta_r %>%
  group_by(source_cat, iso3c, serial_cat_num) %>%
  arrange(year) %>%
  mutate(
    serial_id = ifelse(serial_cat == "Y", 0:n(), serial_id),
    # period = indicating the years of the report (for the same report type)
    period = ifelse(
      min(as.numeric(year), na.rm = T) < max(as.numeric(year2), na.rm = T),
      paste0(
        min(as.numeric(year), na.rm = T),
        max(as.numeric(year2), na.rm = T)
      ),
      paste0(year)
    )
  ) %>%
  ungroup()

meta_r <- meta_r %>%
  mutate(
    sourceID = paste0(
      source_cat, "-", iso3c, "-", period, "-", serial_cat,
      sprintf("%02d", as.numeric(serial_cat_num))
    )
  ) %>%
  mutate(
    UUID = ifelse(
      !year == year2,
      paste0(sourceID, "-", sprintf("%02d", as.numeric(serial_id))),
      paste0(
        source_cat, "-", iso3c, "-", year, "-", serial_cat,
        sprintf("%02d", as.numeric(serial_cat_num)), "-",
        sprintf("%02d", as.numeric(serial_id))
      )
    )
  )


# keep the UUIDs of earlier releases (added in V1.4) --------------------------
# A UUID, once published, is not changed or reused. The UUIDs above are made
# from the files released now, so they change when a series gets a new file
# (period) or loses one (series number, serial id). Therefore:
# - a file that had a UUID in the filing DB of the previous release keeps it;
# - a new file gets the series number of its description (if that
#   description already has one for the same source and country), otherwise
#   the largest series number used for that source and country + 1; and, for
#   yearly (Y) series, the largest serial id used in that series + 1. Weekly
#   and monthly files keep the serial id of the filing DB.
# "Used" means every UUID in the filing DB of the previous release (released
# or not) and the ad hoc UUIDs of the gap-filling project.
f_prev <- read_xlsx(paste0(dev_path, "archive/filingDB_allV_", prev_version, ".xlsx")) %>% # previous release (release_config.R)
  filter(!is.na(UUID))
adhoc_uuids <- unique(read.csv(paste0(dev_version_path, "AdHoc_gapfilling_to_V1.4_records.csv"))$UUID) # CHECK each release: ad hoc records file
used_uuids <- unique(c(f_prev$UUID, adhoc_uuids))

uuid_re <- "^(.+?)-(.+)-([0-9]{4,8})-([WMY])([0-9]+)-([0-9]+)$"
uuid_parts <- function(u) {
  ok <- grepl(uuid_re, u)
  data.frame(
    UUID = u[ok], src = sub(uuid_re, "\\1", u[ok]), iso = sub(uuid_re, "\\2", u[ok]),
    scat = sub(uuid_re, "\\4", u[ok]), num = as.integer(sub(uuid_re, "\\5", u[ok])),
    sid = as.integer(sub(uuid_re, "\\6", u[ok])), stringsAsFactors = FALSE
  )
}
used <- uuid_parts(used_uuids)

# 1. files of the previous release: same standard_filename, else same UUID_old
prev_sf <- f_prev[!is.na(f_prev$standard_filename), c("standard_filename", "UUID")]
prev_sf <- prev_sf[!duplicated(prev_sf$standard_filename), ]
prev_uo <- f_prev[!is.na(f_prev$UUID_old), c("UUID_old", "UUID")]
prev_uo <- prev_uo[!duplicated(prev_uo$UUID_old), ]
meta_r$UUID_prev <- prev_sf$UUID[match(meta_r$standard_filename, prev_sf$standard_filename)]
by_uo <- is.na(meta_r$UUID_prev) & !is.na(meta_r$UUID_old)
meta_r$UUID_prev[by_uo] <- prev_uo$UUID[match(meta_r$UUID_old[by_uo], prev_uo$UUID_old)]
is_new <- is.na(meta_r$UUID_prev)
meta_r$UUID[!is_new] <- meta_r$UUID_prev[!is_new]

# 2. new files: series number by description, serial id = largest used + 1
prev_desc <- merge(
  data.frame(UUID = f_prev$UUID, metadata_description = trimws(f_prev$metadata_description), stringsAsFactors = FALSE),
  used, by = "UUID"
)
new_rows <- which(is_new)
new_rows <- new_rows[order(meta_r$source_cat[new_rows], meta_r$iso3c[new_rows], meta_r$year[new_rows])]
for (i in new_rows) {
  src <- meta_r$source_cat[i]
  iso <- meta_r$iso3c[i]
  scat <- meta_r$serial_cat[i]
  d <- prev_desc[prev_desc$src == src & prev_desc$iso == iso &
    prev_desc$metadata_description %in% trimws(meta_r$metadata_description[i]), ] # spaces at the ends are ignored
  if (nrow(d) > 0) {
    num <- as.integer(names(which.max(table(d$num))))
  } else {
    same <- used$src == src & used$iso == iso
    num <- if (any(same)) max(used$num[same]) + 1L else 1L
    # later new files with the same description get the same number
    prev_desc <- rbind(prev_desc, data.frame(UUID = NA, metadata_description = trimws(meta_r$metadata_description[i]),
      src = src, iso = iso, scat = scat, num = num, sid = NA, stringsAsFactors = FALSE))
  }
  if (scat == "Y") {
    in_series <- used$src == src & used$iso == iso & used$scat == scat & used$num == num
    sid <- if (any(in_series)) max(used$sid[in_series]) + 1L else 0L
  } else {
    sid <- as.integer(meta_r$serial_id[i])
  }
  first <- if (meta_r$year[i] != meta_r$year2[i]) meta_r$period[i] else meta_r$year[i]
  u <- sprintf("%s-%s-%s-%s%02d-%02d", src, iso, first, scat, num, sid)
  meta_r$UUID[i] <- u
  used <- rbind(used, uuid_parts(u))
}

# 3. checks (the run stops if one fails)
new_uuid <- meta_r$UUID[is_new]
cat("files with the UUID of the previous release:", sum(!is_new), "| new UUIDs:", length(new_uuid), "\n")
print(sort(new_uuid))
stopifnot(
  # every file of the previous release keeps its UUID
  identical(meta_r$UUID[!is_new], meta_r$UUID_prev[!is_new]),
  # new UUIDs: period part of 4 or 8 digits, never used before, no duplicates
  all(grepl("^[^-]+-[^-]+-([0-9]{4}|[0-9]{8})-[WMY][0-9]{2,3}-[0-9]{2,}$", new_uuid)),
  !any(new_uuid %in% used_uuids),
  !anyDuplicated(meta_r$UUID)
)
rm(f_prev, adhoc_uuids, uuid_re, uuid_parts, used, prev_sf, prev_uo, by_uo, is_new,
   prev_desc, new_rows, i, src, iso, scat, d, num, sid, first, u, new_uuid)

# !!!! check if any duplicated UUID
meta_r %>%
  group_by(UUID) %>%
  tally() %>%
  filter(n > 1)

plyr::count(is.na(meta_r$standard_filename))


###### CASE DEFINITION =========================================

cdf <- rbind(cdf, f3_cdf)

plyr::count(meta_r$standard_filename %in% cdf$standard_filename) # should be all TRUE
meta_r$standard_filename[!meta_r$standard_filename %in% cdf$standard_filename]

meta_r <- merge(meta_r, cdf, by = c("standard_filename"), all.x = T)

# check any NAs in case definition
summary(is.na(meta_r$case_definition_original))
unique(meta_r$sourceID[is.na(meta_r$case_definition_original)])

meta_r <- meta_r %>%
  select(
    version,
    UUID,
    released,
    source_cat,
    country,
    period,
    case_definition_original,
    case_definition_standardised,
    NOTES,
    original_filename,
    standard_filename,
    UUID_old,
    metadata_description:metadata_steps
  )


# data not included in the release
cdf_nr <- cdf %>%
  filter(!standard_filename %in% meta_r$standard_filename)

# files not released now keep the UUID they had in the previous release, if
# any, so that it is never given to another file; they are marked "N (retired)"
# (added in V1.4)
f_prev_uuid <- read_xlsx(paste0(dev_path, "archive/filingDB_allV_", prev_version, ".xlsx")) %>%
  filter(!is.na(UUID) & !is.na(standard_filename)) %>%
  distinct(standard_filename, .keep_all = TRUE) %>%
  select(standard_filename, UUID_prev = UUID)

meta_nr <- m %>%
  filter(released == "N") %>%
  mutate(source_cat = gsub("_", "", source_cat)) %>%
  mutate(period = gsub("_|-", "", year)) %>%
  merge(., cdf_nr, by = c("standard_filename"), all.x = T) %>%
  left_join(f_prev_uuid, by = "standard_filename") %>%
  mutate(
    UUID = UUID_prev,
    released = ifelse(!is.na(UUID_prev), "N (retired)", released)
  ) %>%
  select(
    version,
    UUID,
    released,
    source_cat,
    country,
    period,
    case_definition_original,
    case_definition_standardised,
    NOTES,
    original_filename,
    standard_filename,
    UUID_old,
    metadata_description:metadata_steps
  )

names(meta_r)
names(meta_nr)

# ad hoc sources of the gap-filling project with a new UUID (added in V1.4) --
# These sources have no row in the filing DB: their UUIDs were made by the
# gap-filling project and are kept. Metadata come from
# AdHoc_gapfilling_source_data_V1.4.csv (written by
# open_dengue_1.4/scripts/AdHoc_gapfilling.R) and case definitions from the
# review table adhoc_case_definition_review.csv (filled by hand).
adhoc_cdf <- read.csv(paste0(dev_version_path, "adhoc_case_definition_review.csv"),
                      fileEncoding = "UTF-8-BOM", colClasses = "character") %>%
  select(UUID, case_definition_original, case_definition_standardised)
adhoc_src <- read.csv(paste0(dev_version_path, "AdHoc_gapfilling_source_data_V1.4.csv"),
                      fileEncoding = "UTF-8", colClasses = "character") %>%
  distinct()
stopifnot(
  setequal(adhoc_cdf$UUID, unique(adhoc_new$UUID)),
  !anyDuplicated(adhoc_cdf$UUID),
  all(adhoc_cdf$UUID %in% adhoc_src$UUID),
  !anyDuplicated(adhoc_src$UUID[adhoc_src$UUID %in% adhoc_cdf$UUID]),
  !any(adhoc_cdf$UUID %in% meta_r$UUID)
)
adhoc_parts <- tstrsplit(adhoc_cdf$UUID, "-", fixed = TRUE)
adhoc_country <- suppressWarnings(countrycode(adhoc_parts[[2]], "iso3c", "country.name"))
adhoc_country <- ifelse(is.na(adhoc_country), adhoc_parts[[2]], adhoc_country) # "ALL", "PICs", ...
meta_adhoc <- adhoc_cdf %>%
  mutate(
    version = version, # from release_config.R
    released = "Y",
    source_cat = adhoc_parts[[1]],
    country = adhoc_country,
    period = adhoc_parts[[3]],
    NOTES = "Ad hoc source of the dengue gap-filling project (OD_gap_filling_public)",
    original_filename = NA,
    standard_filename = NA,
    UUID_old = NA
  ) %>%
  left_join(adhoc_src, by = "UUID")
meta_r <- bind_rows(meta_r, meta_adhoc[, names(meta_r)])
cat("ad hoc sources added to the source data:", nrow(meta_adhoc), "\n") # 119
rm(adhoc_src, adhoc_parts, adhoc_country, meta_adhoc)

meta_all <- rbind(meta_r, meta_nr) %>% arrange(UUID, country, period)


# attach UUID to data
data1 <- merge(
  data[!is.na(data$UUID_old), ],
  meta_all[, c("UUID_old", "case_definition_standardised", "UUID")],
  by = c("UUID_old"),
  all.x = T
) %>%
  mutate(
    UUID = ifelse(
      grepl("zero", source_cat_old),
      paste0(UUID, " (Zero filling)"),
      ifelse(
        grepl("imputed", source_cat_old),
        paste0(UUID, " (Imputed)"),
        paste0(UUID)
      )
    )
  ) %>%
  select(-UUID_old, -standard_filename, -original_filename, -source_cat_old)

data2 <- merge(
  data[is.na(data$UUID_old), ],
  meta_all[, c("standard_filename", "case_definition_standardised", "UUID")],
  by = c("standard_filename"),
  all.x = T
) %>%
  mutate(
    UUID = ifelse(
      grepl("zero", source_cat_old),
      paste0(UUID, " (Zero filling)"),
      ifelse(
        grepl("imputed", source_cat_old),
        paste0(UUID, " (Imputed)"),
        paste0(UUID)
      )
    )
  ) %>%
  select(-UUID_old, -standard_filename, -original_filename, -source_cat_old)


data2[is.na(data2$case_definition_standardised)]


names(data1)
names(data2)
summary(is.na(data1$case_definition_standardised))
summary(is.na(data2$case_definition_standardised))
summary(is.na(data1$UUID))
summary(is.na(data2$UUID))

master <- rbind(data1, data2)

# ad hoc records with a new UUID (from OD_data_merge_V1.4.R), with the case
# definitions of the review table read above
adhoc_rows <- adhoc_new %>%
  select(-case_definition_standardised) %>%
  left_join(adhoc_cdf[, c("UUID", "case_definition_standardised")], by = "UUID") %>%
  transmute(
    adm_0_name,
    adm_0_code = NA,
    adm_1_name,
    adm_1_code = NA,
    adm_2_name,
    adm_2_code = NA,
    calendar_start_date = as.character(calendar_start_date),
    calendar_end_date = as.character(calendar_end_date),
    dengue_total,
    raw_data,
    case_definition_standardised,
    UUID
  )
stopifnot(!anyNA(adhoc_rows$case_definition_standardised))
master <- rbindlist(list(master, adhoc_rows), use.names = TRUE)
cat("ad hoc rows with a new UUID added:", nrow(adhoc_rows), "\n") # 2538
rm(adhoc_rows, adhoc_new, adhoc_cdf)

# use one spelling for the confirmed case definition ("confirmed" -> "Confirmed")
master$case_definition_standardised[master$case_definition_standardised == "confirmed"] <- "Confirmed"

summary(master$dengue_total)
summary(is.na(master))

unique(master$adm_0_name[is.na(master$dengue_total)])
unique(master$UUID[is.na(master$dengue_total)])

# missing dengue_total - manual edits
master$dengue_total[
  master$adm_0_name == "China" & is.na(master$dengue_total)
] <- 62

# remove NAs from Philippines, India, Haiti
master <- master[!is.na(master$dengue_total)]

# remove records of earlier releases with known errors (added in V1.4) ---------
# Only rows that came from earlier releases (raw_data V1_0, V1_1, V1_3) are
# removed.
#
# 1. Rows corrected by an ad hoc record. For some sources of earlier releases
#    the gap-filling project entered the source again; its record has the same
#    UUID, place and period, and a different count (it is added only when the
#    count differs: open_dengue_1.4/scripts/AdHoc_gapfilling.R). The row of the
#    earlier release is then removed and the ad hoc record kept. Rows whose
#    count was the same are not in the ad hoc records and stay as they are.
#    In V1.3.1 this concerns Malaysia 2014 (WHOWPRO-ALL-2016-W01-03, weekly
#    values one week too early from 27 July 2014), Yemen 2016
#    (WHOEMRO-ALL-2016-Y01-00, 7 weeks one week too early) and New Caledonia
#    2019 (WHOWPRO-ALL-2019-W01-01, weeks that differ from the report).
old_release <- grepl("^V1_[013]_", master$raw_data)
is_adhoc <- grepl("_AdHoc_gapfilling_to_V1[.]4_records[.]csv$", master$raw_data)
place_period <- function(d) {
  a1 <- iconv(d$adm_1_name, "", "UTF-8", sub = "?"); a1[is.na(a1)] <- "" # some names are not valid UTF-8
  a2 <- iconv(d$adm_2_name, "", "UTF-8", sub = "?"); a2[is.na(a2)] <- ""
  paste(sub(" [(].*[)]$", "", d$UUID), toupper(d$adm_0_name), toupper(a1), toupper(a2),
        as.character(d$calendar_start_date), as.character(d$calendar_end_date))
}
pp <- place_period(master)
replaced_by_adhoc <- old_release & pp %in% pp[is_adhoc]
print(table(sub(" [(].*[)]$", "", master$UUID[replaced_by_adhoc]))) # V1.3.1: Malaysia 2014 51, New Caledonia 2019 6, Yemen 2016 50
master <- master[!replaced_by_adhoc]
rm(is_adhoc, place_period, pp, replaced_by_adhoc)

# 2. Rows with an error and no corrected value
old_release <- grepl("^V1_[013]_", master$raw_data)
cty <- toupper(master$adm_0_name)
sd <- as.character(master$calendar_start_date)
known_errors <- list(
  # Malaysia 2014: the week of 27 July 2014, where the one-week shift starts
  # (its value belongs to the next week; no ad hoc record for this week)
  malaysia_2014 = master$UUID == "WHOWPRO-ALL-2016-W01-03" & cty == "MALAYSIA" &
    sd == "2014-07-27",
  # last two weeks of 2020
  malaysia_2020 = master$UUID == "WHOWPRO-ALL-2020-W01-51" & cty == "MALAYSIA" &
    sd > "2020-12-12",
  # last week of 2018 and of 2019
  sri_lanka_2018_2019 = cty == "SRI LANKA" &
    master$UUID %in% c("MOH-LKA-2018-Y01-08", "MOH-LKA-2019-Y01-09") &
    sd %in% c("2018-12-23", "2019-12-22")
  # Sources whose rows are all removed (Bolivia, Costa Rica and Nicaragua PAHO
  # subnational, Taiwan V1.1, Oman 2001-2018) and the excluded countries are
  # removed earlier, before the UUIDs are given ("remove data before the UUIDs
  # are given"). Afghanistan 2023 weekly (WHOEMRO-AFG-2023-W02-52) is kept: the
  # gap-filling project entered the same report again with the same counts.
)
print(sapply(known_errors, function(x) sum(x & old_release, na.rm = TRUE))) # V1.3.1: 1, 2, 2
drop_known <- Reduce(`|`, known_errors) & old_release
drop_known[is.na(drop_known)] <- FALSE
master <- master[!drop_known]
rm(old_release, cty, sd, known_errors, drop_known)

master[master$dengue_total < 0, ]
summary(master$dengue_total) # !!! Check any NAs / abnormal values

# check any duplicated rows
dup <- master %>%
  group_by(
    adm_0_name,
    adm_1_name,
    adm_2_name,
    calendar_start_date,
    calendar_end_date,
    dengue_total,
    UUID
  ) %>%
  filter(n() > 1)
nrow(dup) # 114 (PICs)

unique(dup$UUID)

# original PSSS weekly reports date error (w5: 1/29-2/4 and w6: 1/30-2/5)
# dates fix resulted in duplicated counts
# this is going to be addressed below

# handling potentiall duplicates from the existing data sources
# Some data sources include the full historical range (e.g. 1991–2025) even when updating only recent years
# This can result in duplicates for overlapping periods (e.g. 2023-2025)
# To avoid this, keep only the row with the highest UUID suffix (e.g. "-01", "-02") per group
check_uuid_list <- c(
  "MOH-AUS-19912025-Y01-00", "MOH-HKG-19942025-Y01-00",
  "MOH-IND-20152024-Y01-00", "MOH-SGP-20122024-Y02-00",
  "MOH-TWN-19982024-Y01-00"
)

# Extract base prefixes (excluding the last "-00")
uuid_prefixes <- sub("-\\d{2}$", "", check_uuid_list)

# Extract rows matching those prefixes
target_rows <- master %>%
  filter(grepl(paste(uuid_prefixes, collapse = "|"), UUID))

# Add a column with the numeric suffix extracted from UUID
target_rows <- target_rows %>%
  mutate(uuid_suffix = as.integer(stringr::str_extract(UUID, "(?<=-)\\d{2}$")))

# For each group, keep the row with the highest UUID suffix (latest version data)
deduped_rows <- target_rows %>%
  group_by(adm_0_name, adm_1_name, adm_2_name, calendar_start_date, calendar_end_date) %>%
  slice_max(order_by = uuid_suffix, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(-uuid_suffix)

# Remove all the original duplicates from master
master <- master %>%
  anti_join(target_rows, by = colnames(master)) %>%
  bind_rows(deduped_rows)

# check again
lapply(uuid_prefixes, function(prefix) {
  master %>%
    filter(grepl(prefix, UUID)) %>%
    group_by(adm_0_name, adm_1_name, adm_2_name, calendar_start_date, calendar_end_date) %>%
    filter(n() > 1)
})


master2 <- master %>%
  group_by(
    adm_0_name,
    adm_0_code,
    adm_1_name,
    adm_1_code,
    adm_2_name,
    adm_2_code,
    calendar_start_date,
    calendar_end_date,
    dengue_total,
    UUID
  ) %>%
  distinct() %>%
  ungroup()

# standardise country names
master2$adm_0_name <- toupper(master2$adm_0_name)
unique(master2$adm_0_name)

master2 <- master2 %>%
  filter(!adm_0_name == "OTHER CARIBBEAN ISLANDS")

master2 <- master2 %>%
  mutate(adm_0_name = recode(adm_0_name,
    "VIETNAM" = "VIET NAM",
    "WALLIS & FUTUNA" = "WALLIS AND FUTUNA",
    "PITCAIRN ISLANDS" = "PITCAIRN",
    "PNG" = "PAPUA NEW GUINEA",
    "PAPUA NE GUINEA" = "PAPUA NEW GUINEA",
    "ST. LUCIA" = "SAINT LUCIA",
    "ST. MARTIN" = "SAINT MARTIN",
    "BONAIRE" = "BONAIRE, SAINT EUSTATIUS AND SABA",
    "LAO PEOPLE'S DEM. REP." = "LAO PEOPLE'S DEMOCRATIC REPUBLIC",
    "LAOS" = "LAO PEOPLE'S DEMOCRATIC REPUBLIC",
    "FSM" = "MICRONESIA (FEDERATED STATES OF)",
    "MICRONESIA (FED. STATES OF)" = "MICRONESIA (FEDERATED STATES OF)",
    "N MARIANA IS" = "NORTHERN MARIANA ISLANDS",
    "NORTHERN MARIANA ISLANDS (COMMONWEALTH OF THE)" = "NORTHERN MARIANA ISLANDS",
    "ECUARDOR" = "ECUADOR",
    "VIRGIN ISLANDS (USA)" = "VIRGIN ISLANDS (US)",
    "ST. KITTS AND NEVIS" = "SAINT KITTS AND NEVIS",
    "ST. VINCENT" = "SAINT VINCENT AND THE GRENADINES",
    "ANTIGUA" = "ANTIGUA AND BARBUDA",
    "BRITISH VIRGIN ISLANDS" = "VIRGIN ISLANDS (UK)",
    "MARSHALL ISLANDS (THE)" = "MARSHALL ISLANDS",
    "NORTHERN MARIANA ISLANDS (THE)" = "NORTHERN MARIANA ISLANDS"
  ))

# Madeira is a region of Portugal: the WHO dashboard lists it as a country
# (added in V1.4)
madeira <- master2$adm_0_name == "AUTONOMOUS REGION OF MADEIRA"
master2$adm_1_name[madeira] <- "Madeira"
master2$adm_0_name[madeira] <- "PORTUGAL"
cat("Madeira rows moved to Portugal adm_1:", sum(madeira), "\n")
rm(madeira)

# Dengue Explorer rows from the ad hoc records of the gap-filling project
# (added in V1.4): Dengue Explorer is used only for country-years with no other
# data, as in the block below. Ad hoc rows with the Dengue Explorer UUID are
# removed where the same country and year (year of the start date) has any
# other row, at any spatial or temporal resolution
de_uuid_adhoc <- meta_all$UUID[meta_all$standard_filename %in% "dengue_explorer_all_countries.csv"]
adhoc_de <- master2$UUID %in% de_uuid_adhoc &
  grepl("_AdHoc_gapfilling_to_V1[.]4_records[.]csv$", master2$raw_data)
country_year <- paste(master2$adm_0_name, year(master2$calendar_start_date))
drop_de <- adhoc_de & country_year %in% country_year[!adhoc_de]
cat("Ad hoc Dengue Explorer rows:", sum(adhoc_de), "| removed (other data in the country-year):",
    sum(drop_de), "| kept:", sum(adhoc_de & !drop_de), "\n")
print(master2[adhoc_de & !drop_de, c("adm_0_name", "calendar_start_date", "dengue_total")])
master2 <- master2[!drop_de, ]
rm(de_uuid_adhoc, adhoc_de, country_year, drop_de)


# checking country-years with no data
no_data <- master2 %>%
  mutate(
    Year = year(calendar_start_date)
  ) %>%
  group_by(adm_0_name, Year) %>%
  tally() %>%
  ungroup() %>%
  complete(adm_0_name, Year, fill = list(n = 0)) %>%
  filter(Year > 1989 & n == 0)

library(countrycode)
no_data$ISO_A0 <- countrycode::countrycode(
  sourcevar = no_data$adm_0_name,
  origin = "country.name",
  destination = "iso3c"
)

unique(no_data$adm_0_name[is.na(no_data$ISO_A0)])
no_data$ISO_A0[no_data$adm_0_name == "SAINT MARTIN"] <- "MAF"

# merge dengue explorer data
# https://ntdhq.shinyapps.io/dengue5/
# a source of V1.3: the file stays in open_dengue_1.3 and its rows keep the V1_3 raw_data label
de <- read.csv(paste0(dev_path, "open_dengue_1.3/source_files/original_name/dengue_explorer_all_countries.csv"))

de_uuid <- meta_all$UUID[meta_all$standard_filename %in% "dengue_explorer_all_countries.csv"] # %in%: ad hoc sources have no standard_filename

de <- de %>%
  transmute(
    adm_0_name = Country,
    Year,
    dengue_total = Cases
  ) %>%
  filter(!is.na(dengue_total))

# Netherlands Antilles: Curacao, Sint Maarten, Bonaire Saba Sint Eustatius
na_rows <- de %>%
  filter(adm_0_name == "Netherlands Antilles" & dengue_total == 0)

territories <- c("Curacao", "Sint Maarten", "Bonaire, Saint Eustatius and Saba")

expanded_rows <- na_rows %>%
  slice(rep(1:n(), each = length(territories))) %>%
  mutate(
    adm_0_name = rep(territories, times = nrow(na_rows)),
    dengue_total = 0
  )

de <- de %>%
  filter(!(adm_0_name == "Netherlands Antilles")) %>%
  bind_rows(expanded_rows)

de$ISO_A0 <- countrycode::countrycode(
  sourcevar = de$adm_0_name,
  origin = "country.name",
  destination = "iso3c"
)

# filter only the rows from de that correspond to missing country-years in no_data
de_useful <- de %>%
  semi_join(no_data, by = c("ISO_A0", "Year"))

unique(de_useful$adm_0_name)

# remove non-endemic countries
de_useful <- de_useful %>%
  filter(!adm_0_name %in% c("Japan", "New Zealand", "Mongolia"))

de_useful <- de_useful %>%
  merge(., no_data %>% select(ISO_A0, adm_0_name),
    by = c("ISO_A0"),
    suffix = c("", "_corrected"), all.x = T
  ) %>%
  mutate(adm_0_name = coalesce(adm_0_name_corrected, adm_0_name)) %>%
  select(-adm_0_name_corrected) %>%
  distinct()

de_useful_clean <- de_useful %>%
  transmute(
    adm_0_name,
    adm_0_code = NA,
    adm_1_name = NA,
    adm_1_code = NA,
    adm_2_name = NA,
    adm_2_code = NA,
    calendar_start_date = paste0(Year, "-01-01"),
    calendar_end_date = paste0(Year, "-12-31"),
    dengue_total,
    raw_data = "V1_3_dengue_explorer_all_countries.csv",
    case_definition_standardised = "Suspected and confirmed",
    UUID = de_uuid
  )

master3 <- rbind(master2, de_useful_clean)
summary(is.na(master3))
master3[master3$dengue_total < 0, ]
summary(master3$dengue_total) # !!! Check any NAs / abnormal values

# check any duplicated rows
master3 %>%
  group_by(
    adm_0_name,
    adm_1_name,
    adm_2_name,
    calendar_start_date,
    calendar_end_date,
    dengue_total,
    UUID
  ) %>%
  filter(n() > 1)


# save master DB
# !!! if this is the final release, update the file name with Version
filename_today <- paste0(git_path, "data/raw_data/masterDB_", today, ".csv")

if (release) {
  filename_md <- gsub(today, version, filename_today)
} else {
  filename_md <- filename_today
}

write.csv(master3, filename_md, row.names = F)



# save filing DB
# !!! if this is the final release, update the file name with the version name
filename_today <- paste0(dev_path, "archive/filingDB_allV_", today, ".xlsx")

if (release) {
  filename_fd <- gsub(today, version, filename_today)
} else {
  filename_fd <- filename_today
}

writexl::write_xlsx(meta_all, filename_fd)


# check: every released source has rows in the master DB (added in V1.4).
# Brazil sources are released without rows on purpose (see the released flag
# above). A source without rows means that its rows were removed after the
# released flag was set; remove such rows before the UUIDs are given instead.
uuid_with_data <- unique(sub(" \\(.*\\)$", "", master3$UUID)) # without " (Imputed)" / " (Zero filling)"
no_rows <- meta_r$UUID[!meta_r$UUID %in% uuid_with_data & meta_r$country != "Brazil"]
if (length(no_rows) > 0) {
  print(no_rows)
  if (release) stop("Released sources without rows in the master DB (listed above)")
  warning("Released sources without rows in the master DB: ", length(no_rows))
}
rm(uuid_with_data, no_rows)

# Publish source data (UUIDs are only assigned for the released data)
meta_public <- meta_r %>%
  select(
    "UUID",
    "source_cat",
    "country",
    "period",
    "case_definition_original",
    "metadata_description",
    "metadata_url",
    "metadata_steps"
  ) %>%
  arrange(desc(source_cat), country, period)

summary(is.na(meta_public))

# save source data
### !!! check filing DB first
# !!! if this is the final release, update the file name with Version
filename_today <- paste0(git_path, "data/raw_data/sourcedata_", today, ".csv")

if (release) {
  filename_sd <- gsub(today, version, filename_today)
} else {
  filename_sd <- filename_today
}

write.csv(meta_public, filename_sd, row.names = F)



# rename source files --------------------
# Everything below copies and renames files. A test run (release = FALSE)
# stops here, after the master DB, filing DB and source data are written.
if (!release) stop("Test run (release = FALSE): stopped before the source files are copied and renamed")

library(tools)

# source files of this release: open_dengue_<v>/source_files/ and its
# subfolders (e.g. thailand_raw_R506_rtf_2003_2024/), copied to original_name/
# and UUID/ in that folder. Ad hoc sources (no standard_filename) have no file.
src_dir <- paste0(dev_version_path, "source_files/")
if (!dir.exists(paste0(src_dir, "original_name")) || !dir.exists(paste0(src_dir, "UUID"))) {
  stop("Make the folders original_name/ and UUID/ in ", src_dir, " first")
}
src_found <- list.files(src_dir, recursive = TRUE, full.names = TRUE)
src_found <- src_found[!grepl("/(original_name|UUID)/", src_found)]

rename_f_list <- meta_all[meta_all$version == version & meta_all$released == "Y" & !is.na(meta_all$standard_filename), ]
rename_f_list <- rename_f_list %>% select(UUID, standard_filename)
rename_f_list$current_name <- src_found[match(rename_f_list$standard_filename, basename(src_found))]
rename_f_list$current_name[is.na(rename_f_list$current_name)] <- paste0(src_dir, rename_f_list$standard_filename[is.na(rename_f_list$current_name)])
rename_f_list$old_name <- paste0(src_dir, "original_name/", rename_f_list$standard_filename)
rename_f_list$UUID_with_ext <- paste0(src_dir, "UUID/", rename_f_list$UUID, ".", file_ext(rename_f_list$old_name))

summary(is.na(rename_f_list))

# Initialise status column
rename_f_list$status <- NA


for (i in 1:nrow(rename_f_list)) {
  if (file.exists(rename_f_list$current_name[i])) {
    original_path <- rename_f_list$old_name[i]
    UUID_path <- rename_f_list$UUID_with_ext[i]

    # Copy files only if either of the destinations doesn't already exist
    if (!file.exists(UUID_path) || !file.exists(original_path)) {
      if (!file.exists(original_path)) {
        file.copy(rename_f_list$current_name[i], original_path)
      }

      if (!file.exists(UUID_path)) {
        file.copy(rename_f_list$current_name[i], UUID_path)
      }

      rename_f_list$status[i] <- "Copied"
    } else {
      rename_f_list$status[i] <- "Already exists"
    }
  } else {
    print(paste("File Not found:", basename(rename_f_list$standard_filename[i])))
    rename_f_list$status[i] <- "Not found"
  }
}




# copy source files from other git repos
rename_f_list_git <- rename_f_list %>%
  filter(status == "Not found")

path <- "C:/Users/AhyoungLim/Dropbox/WORK/OpenDengue/"

# WHO global dashboard
rename_f_list_git <- rename_f_list_git %>%
  mutate(current_name2 = ifelse(grepl("global-data", standard_filename),
    paste0(path, "DengueCrawler/Downloads/", standard_filename), NA
  ))

# WHO SEARO
rename_f_list_git <- rename_f_list_git %>%
  mutate(current_name2 = ifelse(grepl("SEARO|Indonesia", standard_filename),
    paste0(path, "SEARO-crawler/output/", standard_filename), current_name2
  ))

# PAHO crawler
rename_f_list_git <- rename_f_list_git %>%
  mutate(current_name2 = ifelse(grepl("paho_for_opendengue", standard_filename),
    paste0(path, "PAHO-cum-inc/transformed_data/", standard_filename), current_name2
  ))

# PAHO crawler: weekly files of the OD download
rename_f_list_git <- rename_f_list_git %>%
  mutate(current_name2 = ifelse(grepl("^PAHO_2014_[0-9]{4}_W", standard_filename),
    paste0(path, "PAHO-crawler-copy/data/OD_DL_20261202/", standard_filename), current_name2 # CHECK each release: local copy of data/OD_DL_<date>/ from the GitHub repository PAHO-crawler-copy
  ))


unique(rename_f_list_git$current_name2)



for (i in 1:nrow(rename_f_list_git)) {
  if (file.exists(rename_f_list_git$current_name2[i])) {
    original_path <- rename_f_list_git$old_name[i]
    UUID_path <- rename_f_list_git$UUID_with_ext[i]

    # Copy files only if either of the destinations doesn't already exist
    if (!file.exists(UUID_path) || !file.exists(original_path)) {
      if (!file.exists(original_path)) {
        file.copy(rename_f_list_git$current_name2[i], original_path)
      }

      if (!file.exists(UUID_path)) {
        file.copy(rename_f_list_git$current_name2[i], UUID_path)
      }

      rename_f_list_git$status[i] <- "Copied"
    } else {
      rename_f_list_git$status[i] <- "Already exists"
    }
  } else {
    print(paste("File Not found:", basename(rename_f_list_git$standard_filename[i])))
    rename_f_list_git$status[i] <- "Not found"
  }
}

# for some mexico source files... (V1.3 only: Mexico files in open_dengue_1.3)
if (version == "V1.3") {
rename_f_list <- meta_all[meta_all$country == "Mexico" & meta_all$released == "Y", ]
rename_f_list <- rename_f_list %>% select(UUID, standard_filename)
rename_f_list$current_name <- paste0(dev_path, "open_dengue_1.3/source_files/", rename_f_list$standard_filename)
rename_f_list$old_name <- paste0(dev_path, "open_dengue_1.3/source_files/original_name/", rename_f_list$standard_filename)
rename_f_list$UUID_with_ext <- paste0(dev_path, "open_dengue_1.3/source_files/UUID/", rename_f_list$UUID, ".", file_ext(rename_f_list$old_name))

rename_f_list$status <- NA


for (i in 1:nrow(rename_f_list)) {
  if (file.exists(rename_f_list$current_name[i])) {
    original_path <- rename_f_list$old_name[i]
    UUID_path <- rename_f_list$UUID_with_ext[i]

    # Copy files only if either of the destinations doesn't already exist
    if (!file.exists(UUID_path) || !file.exists(original_path)) {
      if (!file.exists(original_path)) {
        file.copy(rename_f_list$current_name[i], original_path)
      }

      if (!file.exists(UUID_path)) {
        file.copy(rename_f_list$current_name[i], UUID_path)
      }

      rename_f_list$status[i] <- "Copied"
    } else {
      rename_f_list$status[i] <- "Already exists"
    }
  } else {
    print(paste("File Not found:", basename(rename_f_list$standard_filename[i])))
    rename_f_list$status[i] <- "Not found"
  }
}
}



s <- basename(src_found)
o <- list.files(path = paste0(src_dir, "original_name"))
uuid <- list.files(path = paste0(src_dir, "UUID"))

length(o) == length(uuid)

file_status <- data.frame(
  filename = unique(c(s, o, uuid)),
  in_source = unique(c(s, o, uuid)) %in% s,
  in_original = unique(c(s, o, uuid)) %in% o
)

file_status %>% arrange(filename)
file_status %>% filter(in_source == TRUE & in_original == FALSE)
file_status %>% filter(in_source == FALSE & in_original == TRUE)
