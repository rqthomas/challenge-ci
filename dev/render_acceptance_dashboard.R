# Renders the dashboard of an acceptance variant (tests/testthat/helper-acceptance.R) so its
# pages can be looked at with position data: the Forecasts and Targets pages' position selector.
#
#   Rscript dev/render_acceptance_dashboard.R depths <output folder>
#   cd <output folder>/site && python3 -m http.server 8000     # then open http://localhost:8000
args <- commandArgs(trailingOnly = TRUE)
variant <- args[1]
out <- normalizePath(args[2], mustWork = FALSE)
suppressMessages(devtools::load_all(quiet = TRUE))
library(testthat)
for (f in list.files("tests/testthat", "^helper-.*\\.R$", full.names = TRUE)) source(f)
test_path <- function(...) file.path("tests/testthat", ...)
keep <- file.path(out, "kept")
result <- run_acceptance(variant, keep_dir = keep)
cfg <- result$cfg
cfg$target_groups$Lakes$targets_file <- file.path(keep, "targets.csv")
cfg$sites$metadata_url <- file.path(keep, "sites.csv")
cfg$github_repo <- "org/acceptance"
cfg$dashboard <- list(title = paste("Acceptance:", variant), n_plot_sites = 2)
# What stage_dashboard_data() writes beside the data contract, for the pages built in R.
readr::write_csv(dashboard_test_variables(cfg), file.path(keep, "dashboard", "variables.csv"))
readr::write_csv(dashboard_sites(cfg), file.path(keep, "dashboard", "sites.csv"))
path <- file.path(out, "challenge_configuration.yaml")
yaml::write_yaml(cfg, path)
render_dashboard(read_config(path, validate = FALSE), out_dir = file.path(out, "site"),
                 content_dir = file.path(out, "no-content"),
                 data_dir = file.path(keep, "dashboard"))
cat("Rendered to", file.path(out, "site"), "\n")
