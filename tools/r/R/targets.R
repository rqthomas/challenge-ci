# The signing region of an S3-compatible store: S3_REGION, else the one an endpoint named
# s3.<region>.<domain> carries (AWS, Backblaze B2, Wasabi, ...), else us-east-1, which stores that
# ignore the region accept.
s3_region <- function(endpoint) {
  region <- Sys.getenv("S3_REGION")
  if (nzchar(region)) return(region)
  named <- regmatches(endpoint, regexec("^https?://s3[.-]([a-z0-9-]+)\\.", endpoint))[[1]]
  if (length(named) == 2) named[2] else "us-east-1"
}

# The bytes of the object at `url`, read through the S3 API with the key from the environment.
private_object <- function(url, key, secret) {
  if (!requireNamespace("paws.storage", quietly = TRUE)) {
    stop("Reading a private bucket needs the paws.storage package: install.packages(\"paws.storage\").",
         call. = FALSE)
  }
  # https://<endpoint>/<bucket>/<object>
  parts <- regmatches(url, regexec("^(https?://[^/]+)/([^/]+)/(.+)$", url))[[1]]
  config <- list(
    credentials = list(creds = list(access_key_id = key, secret_access_key = secret)),
    endpoint = parts[2], region = s3_region(parts[2]), s3_force_path_style = TRUE
  )
  # Newer paws sends a checksum with every request; ask it not to, which some S3-compatible
  # stores need (older paws does not have the setting).
  s3 <- tryCatch(
    paws.storage::s3(config = c(config, list(request_checksum_calculation = "when_required"))),
    error = function(e) paws.storage::s3(config = config)
  )
  s3$get_object(Bucket = parts[3], Key = parts[4])$Body
}

#' Read the challenge's targets
#'
#' Reads a parquet file (the challenge's native format) or a CSV (`.csv` or `.csv.gz`), told by
#' the name. A public store is read by its address: a parquet file is downloaded to a temporary
#' file and read with the nanoparquet package. With `S3_KEY` and `S3_SECRET` set, the same address
#' is read through the S3 API with the key, which also works when the bucket is private (this
#' needs the paws.storage package; `S3_REGION` sets the signing region when the endpoint does not
#' name it).
#'
#' @param url The targets file: an address or a path. Default: the challenge's, see
#'   [challenge_url()].
#' @param columns Columns to keep (all when `NULL`).
#' @return A tibble.
#' @export
read_targets <- function(url = challenge_url("targets_url"), columns = NULL) {
  key <- Sys.getenv("S3_KEY")
  secret <- Sys.getenv("S3_SECRET")
  parquet <- grepl("\\.parquet(\\?.*)?$", url)
  if (parquet && !requireNamespace("nanoparquet", quietly = TRUE)) {
    stop("Reading parquet targets needs the nanoparquet package: install.packages(\"nanoparquet\").",
         call. = FALSE)
  }
  read_local <- function(path) {
    out <- if (parquet) {
      tibble::as_tibble(nanoparquet::read_parquet(path))
    } else {
      readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
    }
    if (is.null(columns)) out else out[, intersect(columns, names(out)), drop = FALSE]
  }
  if (!is_url(url)) return(read_local(url))                    # a path on this machine
  local <- tempfile(fileext = if (parquet) ".parquet" else if (grepl("\\.gz", url)) ".csv.gz" else ".csv")
  on.exit(unlink(local))
  if (!nzchar(key) || !nzchar(secret)) {
    utils::download.file(url, local, mode = "wb", quiet = TRUE)
    return(read_local(local))
  }
  writeBin(private_object(url, key, secret), local)
  read_local(local)
}
