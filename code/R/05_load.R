# Step 5. Load: cleaning and tables run here from the files in data/ (R/01_clean.R, R/02_tables.R), once, with the decisions of R/01_clean.R section 1
# as published in edition 3: list A (every table of the analysis) and the objects of the run (the cleaned contacts mh, the patients pt, the hospital
# claims of the patients skinrtl) are the basis of every exhibit and number of the paper. Reads data/*.rds; writes nothing. Result: A and CL (the
# environment of the run, which holds mh, pt, skinrtl, ml and the lookups).
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
CL <- new.env()
sys.source("R/01_clean.R", envir = CL)
sys.source("R/02_tables.R", envir = CL)
A <- fix64(CL$A)
