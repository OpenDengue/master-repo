library(dplyr)
library(readr)
library(jsonlite)

# Builds assets/metadata.json (country, data type, region, first and last
# date) for the download page (script.js). git_path and the release version
# come from the shared release settings in OpenDengue-Dev.
source(file.path(
  Sys.getenv("OD_ROOT", "C:/Users/AhyoungLim/Dropbox/WORK/OpenDengue/"),
  "OpenDengue-Dev/release_config.R"
))

dt_heatmap <- read.csv(paste0(git_path, "heatmap.csv"))

region_lookup <- dt_heatmap %>%
  select(region, adm_0_name) %>%
  distinct() %>%
  mutate(adm_0_name = toupper(adm_0_name))

# List all CSV files
csv_files <- list.files(paste0(git_path, "data/releases/", version, "/"),
  pattern = paste0("_extract_", version_file, "\\.csv$"), full.names = TRUE
)

metadata_list <- lapply(csv_files, function(file_path) {
  file_name <- basename(file_path)
  match <- regmatches(file_name, regexec(paste0("^(.*?)_extract_", version_file, "\\.csv$"), file_name))[[1]]

  if (length(match) != 2) {
    cat("Skipping (no match):", file_name, "\n")
    return(NULL)
  }

  data_type <- match[2]

  df <- tryCatch(read_csv(file_path, show_col_types = FALSE), error = function(e) {
    cat("Error reading:", file_name, "-", e$message, "\n")
    return(NULL)
  })

  # Region is the OD region from heatmap.csv. Countries without an OD region
  # (left out of heatmap.csv) are left out of the download explorer too.
  df <- df %>%
    left_join(region_lookup, by = "adm_0_name") %>%
    filter(!is.na(region)) %>%
    select(adm_0_name, calendar_start_date, calendar_end_date, region)

  if (is.null(df)) {
    return(NULL)
  }
  if (!all(c("adm_0_name", "calendar_start_date", "calendar_end_date") %in% names(df))) {
    cat("Missing required columns in", file_name, "\n")
    return(NULL)
  }

  df <- df %>%
    mutate(
      start_date = as.Date(calendar_start_date),
      end_date = as.Date(calendar_end_date)
    ) %>%
    group_by(adm_0_name, region) %>%
    summarise(
      dataType = data_type,
      start_date = format(min(start_date), "%Y-%m-%d"),
      end_date = format(max(end_date), "%Y-%m-%d"),
      .groups = "drop"
    )

  return(df)
})

# Combine and write JSON
metadata_df <- bind_rows(metadata_list)
write_json(metadata_df, paste0(git_path, "assets/metadata.json"), pretty = TRUE, auto_unbox = TRUE)
