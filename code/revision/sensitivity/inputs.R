if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
}
args <- commandArgs(TRUE)
if (length(args) != 2L) stop("Usage: run_sensitivity.R PRIVATE_STUDY_ROOT OUTPUT_DIRECTORY")
project <- normalizePath(args[1L], winslash="/")
dir.create(args[2L], recursive=TRUE, showWarnings=FALSE)
outdir <- normalizePath(args[2L], winslash="/")
source_dir <- dirname(here)
private_lib <- file.path(project, "renv", "library", .Platform$OS.type,
  paste0("R-", R.version$major, ".", strsplit(R.version$minor, ".", fixed=TRUE)[[1L]][1L]), R.version$platform)
if (dir.exists(private_lib)) .libPaths(c(private_lib, .libPaths()))
source(file.path(source_dir, "read_study.R"), encoding="UTF-8")
source(file.path(source_dir, "model_functions.R"), encoding="UTF-8")
source(file.path(source_dir, "Figure1_ANCOVA.R"), encoding="UTF-8")
source(file.path(source_dir, "apply_BH.R"), encoding="UTF-8")
study <- read_study(project, file.path(dirname(source_dir), "STEP1_data_integration.R"))
d <- study$four
t3 <- study$three
cluster <- study$cluster
qn <- study$questions
N <- nrow(d)
G <- max(cluster)
num <- function(x) as.numeric(as.character(x))
age <- num(d$age)
age_c <- age - mean(age)
sex <- num(d$sex)
m <- num(d[[qn[13L]]])
y <- num(d[[qn[31L]]])
data <- d
dest <- outdir
numeric_value <- num
outcomes <- list(thoughts=m, self_harm=y)
indicators <- list(school=qn[c(17,30,33)], internet=qn[c(23,26,35)], injury=qn[c(14,24,25)])
