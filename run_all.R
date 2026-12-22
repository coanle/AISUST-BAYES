# Run from the project root (open Eurobarometro.Rproj, or setwd() to this folder).
source("script/01_data_import.R")
source("script/02_main_analysis.R")
source("script/03_robustness.R")
source("script/04_dag.R")

writeLines(capture.output(sessionInfo()), "results/session_info.txt")
