#' Project data locations
#'
#' Named list of absolute paths to the project's data and output folders.
#' Paths inside the project are resolved from the project root with
#' [here::here()] when the package is loaded.
#'
#' @examples
#' \dontrun{
#' file.path(project_paths$processed, "stiff_sps_full.parquet")
#' }
project_paths <- list(
  data = "/Volumes/TytellLab$/NewData/ElongateFoils/ElongateFoil_DorsalandAnalFins",
  raw = here::here("data/raw"),
  metadata = here::here("data/metadata"),
  processed = here::here("data/processed"),
  notes = here::here("data/notes"),
  figures = here::here("output/figures"),
  reference = here::here("reference_code")
)
