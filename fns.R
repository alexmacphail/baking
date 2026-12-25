library(fs)
library(tidyverse)
library(wildrtrax)
library(jsonlite)

# Download clips, convert to WAV, and move them into the repo
get_clips <- function(repo = ".", species = NULL, n_clips = 1, organization = "COE", project_pattern = "Acoustic Monitoring") {
  tmp <- file_temp("clips_")
  dir_create(tmp)
  on.exit(dir_delete(tmp))  # removes leftover FLACs and JPEGs

  tags <- wt_get_projects("ARU") |>
    filter(organization_name == organization,
           grepl(project_pattern, project)) |>
    pull(project_id) |>
    map_dfr(\(x) wt_download_report(x, "ARU", "tag"))

  if (!is.null(species)) {
    tags <- filter(tags, species_code %in% species)
  }
  if (nrow(tags) == 0) stop("No matching tags found.")

  tags |>
    arrange(left_freq_filter_tag_peak_level_dbfs) |>
    slice_head(n = n_clips) |>
    wt_download_media(output = tmp, type = "tag_clip_audio")

  dir_ls(tmp, recurse = TRUE, regexp = "\\.flac$") |>
    walk(\(x) seewave::wav2flac(x, reverse = TRUE))

  wavs <- dir_ls(tmp, recurse = TRUE, regexp = "\\.wav$")
  file_move(wavs, path(repo, path_file(wavs)))
}

# Rebuild strudel.json from every WAV in the repo
build_strudel_json <- function(repo = ".", base_url = "https://raw.githubusercontent.com/alexmacphail/baking/main/") {
  files <- path_file(dir_ls(repo, regexp = "\\.wav$"))
  species <- str_extract(files, "(?<=__)[A-Z]{4}(?=__)")
  bank <- lapply(split(files, species), I)

  write_json(c(list(`_base` = base_url), bank),
             path(repo, "strudel.json"),
             auto_unbox = TRUE, pretty = TRUE)
}

update_samples <- function(repo = ".", ...) {
  get_clips(repo, ...)
  build_strudel_json(repo)
}

update_samples(species = "WTSP", n_clips = 1)
