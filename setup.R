# Run once from the extracted package folder: Rscript --vanilla setup.R
source("analysis.R")
dir.create(".library",showWarnings=FALSE)
.libPaths(c(normalizePath(".library"),.libPaths()))
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org",lib=".library")
require_packages(packages)
message("Dependencies ready. Package versions will be recorded with each analysis run.")
