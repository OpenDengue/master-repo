# Builds heatmap.csv for the website: the best temporal and spatial resolution
# available for each country and year, for every release version. The home page
# coverage heatmap reads this file, and scripts/metadata_json.R and
# scripts/resources.R take each country's region from it.
#
# Regions are OpenDengue (OD) regions, listed in this fixed order everywhere on
# the website: North & Central America; Europe, Middle East & North Africa;
# East & Southeast Asia; Caribbean; South Asia; Pacific Islands; South America;
# Sub-Saharan Africa. The country-to-region list below comes from the od_region
# column of the gap-filled dataset
# (OD_gap_filling_public, runs/mi_full/mi50/opendengue_gap_filled_MI.csv).
#
# Countries without an OD region are left out of the heatmap and of the
# download explorer: Canada, Mongolia, New Zealand, Pitcairn, Republic of Korea.
#
# Versions: V1.0, V1.1, V1.2.2, V1.3.1 and V1.4. A version whose release
# extracts do not exist yet (V1.4 until it is released) is skipped.
#
# Output: heatmap.csv in the repository root (read by index.qmd).

pacman::p_load("dplyr", "lubridate", "tidyr", "tidyverse", "knitr", "stringi", "zoo", "data.table", "ggplot2", "sf", "rnaturalearth", "sf", "rnaturalearthdata", "distill", "downloadthis", "patchwork", "plotly", "showtext", "here", "htmlwidgets", "crosstalk")
showtext_auto()
font_add_google("Open Sans")

git_path <- "C:/Users/AhyoungLim/Dropbox/WORK/OpenDengue/master-repo-alim/master-repo/"
library(odtools) # Year_checker()

excluded_countries <- c("CANADA", "MONGOLIA", "NEW ZEALAND", "PITCAIRN", "REPUBLIC OF KOREA")

prepare_heatmap_data <- function(version) {
  version_path <- gsub("_", ".", version)

  spatial_path <- paste0(git_path, "data/releases/", version_path, "/Spatial_extract_", version, ".csv")
  temporal_path <- paste0(git_path, "data/releases/", version_path, "/Temporal_extract_", version, ".csv")

  # Placeholder versions (for example V1.4 before its release) have no files yet
  if (!file.exists(spatial_path) || !file.exists(temporal_path)) {
    message("Skipping ", version, ": release extracts not found")
    return(NULL)
  }

  # Load and filter spatial data
  S_data <- read.csv(spatial_path) %>%
    filter(!adm_0_name %in% excluded_countries) %>%
    Year_checker()

  # Load and filter temporal data
  T_data <- read.csv(temporal_path) %>%
    filter(!adm_0_name %in% excluded_countries) %>%
    Year_checker()

  # Process temporal resolution
  temp_boolean <- T_data %>%
    mutate(T_res = ifelse(T_res == "Week", 2,
      ifelse(T_res == "Month", 1, 0)
    )) %>%
    group_by(adm_0_name, Year, T_res) %>%
    tally() %>%
    arrange(adm_0_name, Year, desc(T_res)) %>%
    group_by(adm_0_name, Year) %>%
    slice_head(n = 1) %>%
    select(-n) %>%
    ungroup() %>%
    complete(adm_0_name, Year) %>%
    mutate(
      T_res_nm = ifelse(T_res == 2, "Weekly",
        ifelse(T_res == 1, "Monthly", "Yearly")
      ),
      T_res_nm = factor(T_res_nm, levels = c("Weekly", "Monthly", "Yearly"))
    ) %>%
    select(-T_res)

  # Process spatial resolution
  spat_boolean <- S_data %>%
    mutate(S_res = ifelse(S_res == "Admin2", 2,
      ifelse(S_res == "Admin1", 1, 0)
    )) %>%
    group_by(adm_0_name, Year, S_res) %>%
    tally() %>%
    arrange(adm_0_name, Year, desc(S_res)) %>%
    group_by(adm_0_name, Year) %>%
    slice_head(n = 1) %>%
    select(-n) %>%
    ungroup() %>%
    complete(adm_0_name, Year) %>%
    mutate(
      S_res_nm = ifelse(S_res == 2, "Admin2",
        ifelse(S_res == 1, "Admin1", "Admin0")
      ),
      S_res_nm = factor(S_res_nm, levels = c("Admin2", "Admin1", "Admin0"))
    ) %>%
    select(-S_res)

  # Combine; keep the upper-case name for the region join, then make the display name
  dt_heatmap <- merge(temp_boolean, spat_boolean, by = c("adm_0_name", "Year"), all = TRUE) %>%
    mutate(
      adm_0_upper = toupper(adm_0_name),
      adm_0_name = tools::toTitleCase(tolower(adm_0_name)),
      adm_0_name = ifelse(adm_0_name == "Virgin Islands (Uk)", "Virgin Islands (UK)",
        ifelse(adm_0_name == "Virgin Islands (Us)", "Virgin Islands (US)", adm_0_name)
      )
    )

  return(dt_heatmap)
}

Versions <- c("V1_0", "V1_1", "V1_2_2", "V1_3_1", "V1_4")

dt_list <- lapply(Versions, function(version) {
  d <- prepare_heatmap_data(version)
  if (is.null(d)) return(NULL)
  d %>% mutate(version = version)
})

data <- rbindlist(dt_list)


# OD regions with their countries (upper-case names as in the release extracts)
od_regions <- list(
  "North & Central America" = c(
    "BELIZE", "COSTA RICA", "EL SALVADOR", "GUATEMALA", "HONDURAS", "MEXICO", "NICARAGUA",
    "PANAMA", "UNITED STATES OF AMERICA"
  ),
  "Europe, Middle East & North Africa" = c(
    "CROATIA", "EGYPT", "FRANCE", "ITALY", "OMAN", "PORTUGAL", "SAUDI ARABIA", "SPAIN",
    "SUDAN", "YEMEN"
  ),
  "East & Southeast Asia" = c(
    "BRUNEI DARUSSALAM", "CAMBODIA", "CHINA", "HONG KONG", "INDONESIA", "JAPAN",
    "LAO PEOPLE'S DEMOCRATIC REPUBLIC", "MACAU", "MALAYSIA", "MYANMAR", "PHILIPPINES",
    "SINGAPORE", "TAIWAN", "THAILAND", "TIMOR-LESTE", "VIET NAM"
  ),
  "Caribbean" = c(
    "ANGUILLA", "ANTIGUA AND BARBUDA", "ARUBA", "BAHAMAS", "BARBADOS", "BERMUDA",
    "BONAIRE, SAINT EUSTATIUS AND SABA", "CAYMAN ISLANDS", "CUBA", "CURACAO", "DOMINICA",
    "DOMINICAN REPUBLIC", "GRENADA", "GUADELOUPE", "HAITI", "JAMAICA", "MARTINIQUE",
    "MONTSERRAT", "PUERTO RICO", "SAINT BARTHELEMY", "SAINT KITTS AND NEVIS", "SAINT LUCIA",
    "SAINT MARTIN", "SAINT VINCENT AND THE GRENADINES", "SINT MAARTEN", "TRINIDAD AND TOBAGO",
    "TURKS AND CAICOS ISLANDS", "VIRGIN ISLANDS (UK)", "VIRGIN ISLANDS (US)"
  ),
  "South Asia" = c(
    "AFGHANISTAN", "BANGLADESH", "BHUTAN", "INDIA", "IRAN (ISLAMIC REPUBLIC OF)", "MALDIVES",
    "NEPAL", "PAKISTAN", "SRI LANKA"
  ),
  "Pacific Islands" = c(
    "AMERICAN SAMOA", "AUSTRALIA", "COOK ISLANDS", "FIJI", "FRENCH POLYNESIA", "GUAM",
    "KIRIBATI", "MARSHALL ISLANDS", "MICRONESIA (FEDERATED STATES OF)", "NAURU",
    "NEW CALEDONIA", "NIUE", "NORTHERN MARIANA ISLANDS", "PALAU", "PAPUA NEW GUINEA", "SAMOA",
    "SOLOMON ISLANDS", "TOKELAU", "TONGA", "TUVALU", "VANUATU", "WALLIS AND FUTUNA"
  ),
  "South America" = c(
    "ARGENTINA", "BOLIVIA", "BRAZIL", "CHILE", "COLOMBIA", "ECUADOR", "FRENCH GUIANA",
    "GUYANA", "PARAGUAY", "PERU", "SURINAME", "URUGUAY", "VENEZUELA"
  ),
  "Sub-Saharan Africa" = c(
    "ANGOLA", "BENIN", "BURKINA FASO", "CABO VERDE", "CAMEROON", "CENTRAL AFRICAN REPUBLIC",
    "CHAD", "COMOROS", "COTE D'IVOIRE", "DEMOCRATIC REPUBLIC OF CONGO", "DJIBOUTI", "ERITREA",
    "ETHIOPIA", "GABON", "GHANA", "GUINEA", "KENYA", "LIBERIA", "MADAGASCAR", "MALI",
    "MAURITANIA", "MAURITIUS", "MAYOTTE", "MOZAMBIQUE", "NIGER", "NIGERIA", "REUNION",
    "SAO TOME AND PRINCIPE", "SENEGAL", "SEYCHELLES", "SIERRA LEONE", "SOMALIA", "SOUTH SUDAN",
    "TOGO", "UNITED REPUBLIC OF TANZANIA"
  )
)

# Create OD region lookup
od_region_lookup <- do.call(rbind, lapply(names(od_regions), function(region) {
  data.frame(
    adm_0_upper = od_regions[[region]],
    region = region,
    stringsAsFactors = FALSE
  )
}))

# Check: every country must have exactly one OD region
stopifnot(!any(duplicated(od_region_lookup$adm_0_upper)))
no_region <- setdiff(unique(data$adm_0_upper), od_region_lookup$adm_0_upper)
if (length(no_region)) stop("Countries without an OD region: ", paste(no_region, collapse = ", "))

# Merge with main dataset
data <- data %>%
  left_join(od_region_lookup, by = "adm_0_upper") %>%
  select(-adm_0_upper)

write.csv(data, paste0(git_path, "heatmap.csv"), row.names = F)

# Columns: adm_0_name, Year, T_res_nm, S_res_nm, version, region

# Convert to data.table for efficient processing
data <- as.data.table(data)

# Split data by version
versions <- unique(data$version)
if (length(versions) < 2) stop("At least two versions needed for comparison.")

# Sort versions to get 'previous' and 'current'
versions <- sort(versions)
prev_data <- data[version == versions[length(versions) - 1]]
curr_data <- data[version == versions[length(versions)]]

# 1. New countries in current version
new_countries <- setdiff(unique(curr_data$adm_0_name), unique(prev_data$adm_0_name))
cat("1. New countries added:", length(new_countries), "\n")

# 2. New country-year tiles for existing countries
common_countries <- intersect(unique(curr_data$adm_0_name), unique(prev_data$adm_0_name))

prev_tiles <- prev_data[adm_0_name %in% common_countries, unique(paste(adm_0_name, Year, sep = "_"))]
curr_tiles <- curr_data[adm_0_name %in% common_countries, unique(paste(adm_0_name, Year, sep = "_"))]

new_tiles <- setdiff(curr_tiles, prev_tiles)
cat("2. New country-year tiles for existing countries:", length(new_tiles), "\n")

# 3. Improved resolution for existing country-years
# Define resolution levels
temporal_levels <- c("Yearly" = 1, "Monthly" = 2, "Weekly" = 3)
spatial_levels <- c("Admin2" = 2, "Admin1" = 1) # Admin2 finer than Admin1

# Add resolution levels
prev_data[, t_level := temporal_levels[T_res_nm]]
prev_data[, s_level := spatial_levels[S_res_nm]]
curr_data[, t_level := temporal_levels[T_res_nm]]
curr_data[, s_level := spatial_levels[S_res_nm]]

# Merge previous and current data by country-year
merged <- merge(
  prev_data, curr_data,
  by = c("adm_0_name", "Year"),
  suffixes = c("_prev", "_curr")
)

# Identify improved resolution
merged[, improved := (t_level_curr > t_level_prev) | (s_level_curr > s_level_prev)]
n_improved <- sum(merged$improved, na.rm = TRUE)
cat("3. Improved resolution for existing country-years:", n_improved, "\n")
