Sys.setenv(GITHUB_PAT = "d9b68eb06316f7e322c660103b187cbbcf024f72")

if (!require(remotes)) {
  install.packages("remotes")
}
if (!require(phifunc)) {
  remotes::install_github("whocov/phifunc", subdir = "phifunc", dep = TRUE, force = TRUE)
}

if (!require(whomapper)) {
  remotes::install_github("whocov/whomapper", dependencies = TRUE)
}

### NB - this package is not currently a dep but may be in the future. we leave this for the future.
# if (!require(soc_test)) {
#   remotes::install_github("whocov/soc_test@bayesian", dependencies = TRUE)
# }
