# ==============================================================================
# run_all.R
# Master script: ingest data then produce all figures.
# Run from the project root: source("run_all.R")
# ==============================================================================

cat("=== SOL Figures Pipeline ===\n\n")

cat("Step 1: Ingesting and tidying data...\n")
source("R/01_ingest.R")

cat("\nStep 2: Generating figures...\n")

scripts <- list.files("R", pattern = "^fig\\d+", full.names = TRUE)
for (s in scripts) {
  cat("  Running", basename(s), "...\n")
  source(s)
}

cat("\n=== Done. Figures saved to output/ ===\n")
