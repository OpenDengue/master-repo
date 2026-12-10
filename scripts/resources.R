# Splits the three release extracts by OD region into assets/ for the
# website download explorer, as a CSV and a zip file holding only that CSV
# (script.js downloads the zip). The region of each country comes from
# heatmap.csv (scripts/heatmap_js.R); countries without an OD region are left
# out. File names use the region name with every run of non-letters replaced
# by "_" (for example "North & Central America" -> "North_Central_America");
# script.js builds the same name. git_path and the release version come from
# the shared release settings in OpenDengue-Dev.
library(dplyr)
source(file.path(
  Sys.getenv("OD_ROOT", "C:/Users/AhyoungLim/Dropbox/WORK/OpenDengue/"),
  "OpenDengue-Dev/release_config.R"
))

dt_heatmap <- read.csv(paste0(git_path, "heatmap.csv"))

region_lookup <- dt_heatmap %>%
  select(region, adm_0_name) %>%
  distinct() %>%
  mutate(adm_0_name = toupper(adm_0_name))

release_dir <- paste0(git_path, "data/releases/", version, "/")

National <- read.csv(paste0(release_dir, "National_extract_", version_file, ".csv")) %>%
  merge(., region_lookup, by = c("adm_0_name"), all.x = T)

Temporal <- read.csv(paste0(release_dir, "Temporal_extract_", version_file, ".csv")) %>%
  merge(., region_lookup, by = c("adm_0_name"), all.x = T) %>%
  filter(!(adm_0_name == "BRAZIL" & S_res == "Admin2"))

Spatial <- Spatial <- read.csv(paste0(release_dir, "Spatial_extract_", version_file, ".csv")) %>%
  merge(., region_lookup, by = c("adm_0_name"), all.x = T) %>%
  filter(!(adm_0_name == "BRAZIL" & S_res == "Admin2"))


save_by_region <- function(dataType) {
  data <- get(dataType)
  # Countries without an OD region (not in heatmap.csv) have no region here
  cat(dataType, "- countries left out (no OD region):",
      paste(sort(unique(data$adm_0_name[is.na(data$region)])), collapse = ", "), "\n")
  data <- data %>% filter(!is.na(region))

  data$region <- as.character(data$region)

  # Get unique region names in the order they appear
  region_names <- unique(data$region)

  # Loop through each region and save the corresponding subset
  for (region in region_names) {
    subset <- data %>% filter(region == !!region)

    # File-safe region name: every run of non-letters becomes "_"
    region_file <- gsub("^_|_$", "", gsub("[^A-Za-z]+", "_", region))
    file_name <- paste0(git_path, "assets/", dataType, "_extract_", region_file, "_", version_file, ".csv")

    write.csv(subset, file_name, row.names = FALSE)
    # zip with the CSV only, at the top level of the archive
    zip::zip(sub("[.]csv$", ".zip", file_name), files = basename(file_name), root = dirname(file_name))
  }
}

save_by_region("National")
save_by_region("Spatial")
save_by_region("Temporal")
