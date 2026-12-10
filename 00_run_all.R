# =============================================================================
# 00_run_all.R -- run the whole replication from start to finish
#
# From a terminal, inside this folder:   Rscript 00_run_all.R
# From RStudio: open this file and click "Source".
# =============================================================================

# Work from the folder that contains this file.
this_file <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NULL)
if (is.null(this_file)) {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg)) this_file <- normalizePath(sub("^--file=", "", arg))
}
if (!is.null(this_file)) setwd(dirname(this_file))

source("01_download_data.R")   # data/raw/      (skip this line to reuse downloaded files)
source("02_build_dataset.R")   # data/data_monthly.csv, .dta
source("03_figureA.R")         # Figure A: output/figureA.png, .pdf, figureA_data.csv
source("04_figureB.R")         # Figure B: output/figureB.png, .pdf, figureB_data.csv
source("05_figureC.R")         # Figure C: output/figureC.png, .pdf, figureC_data.csv, table1.csv
source("06_figureD.R")         # Figure D: output/figureD.png, .pdf, figureD_data.csv, table2.csv

# All four figures in one PDF, in order A-D
qpdf::pdf_combine(file.path("output", paste0("figure", c("A", "B", "C", "D"), ".pdf")),
                  file.path("output", "figures_A-D.pdf"))
cat("Saved output/figures_A-D.pdf\n")
