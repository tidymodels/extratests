# Snapshot variant for messages that differ between released and development
# versions of tune. Returns NULL (the default snapshot) for released versions.
tune_dev_variant <- function() {
  if (packageVersion("tune") > "2.1.0") "tune-dev" else NULL
}
