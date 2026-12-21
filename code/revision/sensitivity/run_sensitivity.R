here <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)[1])))
args <- commandArgs(TRUE)
if(length(args)!=2L) stop("Usage: run_sensitivity.R PRIVATE_STUDY_ROOT OUTPUT_DIRECTORY")
rscript <- file.path(R.home("bin"),if (.Platform$OS.type=="windows") "Rscript.exe" else "Rscript")
for(stage in c("01_categorical.R","03_compare.R","04_check.R","05_precision.R")) {
  message(stage)
  status <- system2(rscript,c("--vanilla",shQuote(file.path(here,stage)),shQuote(args[1]),shQuote(args[2])))
  if(status!=0) stop("Failed at ",stage)
}
