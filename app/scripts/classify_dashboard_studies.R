# Standalone classification script; can be sourced from any working directory.
if (!requireNamespace("writexl", quietly=TRUE)) stop("Install writexl first")
# Identify the source file location when run with source() or RStudio.
source_paths <- unlist(lapply(sys.frames(), function(f) f$ofile), use.names=FALSE)
script_dir <- if (length(source_paths)) dirname(normalizePath(tail(source_paths, 1), mustWork=FALSE)) else getwd()
if (requireNamespace("rstudioapi", quietly=TRUE) && rstudioapi::isAvailable()) {
  active <- tryCatch(rstudioapi::getSourceEditorContext()$path, error=function(e) "")
  if (length(active) && nzchar(active) && file.exists(active)) script_dir <- dirname(active)
}
ancestors <- function(p) {
  p <- normalizePath(p, mustWork=FALSE)
  out <- p
  for (i in seq_len(4)) { p <- dirname(p); out <- c(out,p) }
  unique(out)
}
roots <- unique(c(ancestors(script_dir), ancestors(getwd())))
folders <- unique(c(file.path(roots,"data"), file.path(roots,"app","data"), roots))
candidates <- unique(unlist(lapply(folders[dir.exists(folders)], function(p) {
  list.files(p, pattern="^rolls_collection_overview.*[.](csv|xlsx)$", full.names=TRUE, ignore.case=TRUE)
})))
candidates <- unique(normalizePath(candidates, mustWork=FALSE))
# If multiple versions exist, let the user select the authoritative version.
if (length(candidates) == 1L) {
  input <- candidates[1]
} else {
  message("Select the current Rolls Collection overview spreadsheet (CSV or XLSX).")
  if (length(candidates)) message("Found multiple candidates: ", paste(candidates, collapse="; "))
  input <- file.choose()
}
input <- normalizePath(input, mustWork=TRUE)
message("Reading: ", input)
if (grepl("[.]xlsx$", input, ignore.case=TRUE)) {
  if (!requireNamespace("readxl", quietly=TRUE)) stop("Install readxl first: install.packages('readxl')")
  x <- as.data.frame(readxl::read_excel(input, sheet="Overview", col_types="text"), check.names=FALSE)
} else if (grepl("[.]csv$", input, ignore.case=TRUE)) {
  x <- read.csv(input, fileEncoding="Windows-1252", check.names=FALSE, colClasses="character", na.strings=c("NA"))
} else stop("Select a CSV or XLSX overview file.")
required <- c("study", "year", "dataset", "dashboard_name", "sample_age", "description")
if (length(setdiff(required,names(x)))) stop("Missing columns: ", paste(setdiff(required,names(x)), collapse=", "))
for (nm in c("ps_manipulation","ed_manipulation","variety","sss")) if (!nm %in% names(x)) x[[nm]] <- rep("", nrow(x))
x[is.na(x)] <- ""
x <- x[nzchar(trimws(x$study)), , drop=FALSE]
# Alaina's instruction: include the 10 most recent distinct study IDs in SSS.
# Rank by study year; break ties using later position in the overview.
years <- suppressWarnings(as.numeric(x$year))
ranked <- order(years, seq_len(nrow(x)), decreasing=TRUE, na.last=NA)
recent_ids <- head(unique(x$study[ranked]), 10L)
message("Most recent SSS studies: ", paste(recent_ids, collapse=", "))
categories <- c("Adult Portion Size", "Energy Density", "Variety", "Sensory-Specific Satiety", "Child Studies")
patterns <- c("portion[ -]+siz(e|es)|portion (choice|option|susceptibility|strategy|opinions)|sandwich unit size|food presentation size|portion density|density portion|portion combined", "energy[ -]+dens(e|ity)|density (fat|portion|methods|information|weightloss)|portion density|macaroni density|vegetable density|content density|\\bed\\s*x\\s*ps\\b|\\bed hormones\\b", "\\bvariety\\b", "sensory[ -]+specific satiety|\\bsss\\b|sensory satiety", "\\b(child|children|kids|preschoolers?|preschool-aged)\\b")
flags <- c("ps_manipulation", "ed_manipulation", "variety", "sss", "")
id_patterns <- c("^(whole_vs_parts|ps_est|plate_size|plate_spoon_size|buffet_plate_size|psxvariety)$", "^(premier_ed|ed_weightloss|nutred_hormones|kids_psxed|milk_edxps|2day_ed|chef_ed)$", "^psxvariety$", "^(sss_yogurt|milk_sss|milk_sss_tastetest|sss_pasta)$", "(?!)")
out <- x[, c("study", "dataset", "dashboard_name", "sample_age", "description")]
for (j in seq_along(categories)) out[[categories[j]]] <- integer(nrow(x))
out[["Recommended dashboards"]] <- out[["Evidence"]] <- out[["Review status"]] <- rep("", nrow(x))
match_word <- function(pattern, text) {
  m <- regexpr(pattern, text, ignore.case=TRUE, perl=TRUE)
  if (m[1] < 0) "" else regmatches(text,m)
}
for (i in seq_len(nrow(x))) {
  hits <- logical(5); evidence <- review <- character()
  age <- tolower(trimws(x$sample_age[i]))
  for (j in seq_along(categories)) {
    d <- match_word(patterns[j], x$description[i]); n <- match_word(patterns[j], x$dashboard_name[i])
    flag <- nzchar(flags[j]) && trimws(x[[flags[j]]][i]) == "1"
    ident <- grepl(id_patterns[j], x$study[i], ignore.case=TRUE, perl=TRUE)
    ok <- (nzchar(d) || nzchar(n) || flag || ident) && (j != 1 || age %in% c("adult","elderly"))
    if (j == 5) { ok <- age == "child"; d <- n <- ""; flag <- ident <- FALSE }
    recent_sss <- j == 4 && x$study[i] %in% recent_ids
    if (recent_sss) ok <- TRUE
    hits[j] <- ok; out[[categories[j]]][i] <- as.integer(ok)
    if (ok) {
      e <- c(if(recent_sss) "Alaina: 10 most recent studies", if(j==5) "sample_age=child", if(nzchar(d)) paste0("description: ",d), if(nzchar(n)) paste0("name: ",n), if(flag) paste0(flags[j],"=1"), if(ident) "study ID cue")
      evidence <- c(evidence,paste0(categories[j],": ",paste(e,collapse=", ")))
      if(j!=5 && !flag && !recent_sss) review <- c(review,"keyword/ID inference")
    }
  }
  if(!nzchar(trimws(x$description[i]))) review <- c(review,"missing description")
  if(!any(hits)) review <- c(review,"no category match")
  if(sum(hits)>1) review <- c(review,"multiple categories")
  out[["Recommended dashboards"]][i] <- if(any(hits)) paste(categories[hits],collapse="; ") else "Collection Overview only"
  out[["Evidence"]][i] <- paste(evidence,collapse="; ")
  out[["Review status"]][i] <- if(length(review)) paste(unique(review),collapse="; ") else "Metadata-supported"
}
by_category <- setNames(lapply(categories,function(k) out[out[[k]]==1, ,drop=FALSE]),categories)
none <- out[rowSums(out[,categories])==0, ,drop=FALSE]
summary <- data.frame(Category=c(categories,"Collection Overview only","Total input"), Rows=c(vapply(by_category,nrow,integer(1)),nrow(none),nrow(out)), Distinct_study_IDs=c(vapply(by_category,function(z) length(unique(z$study)),integer(1)),length(unique(none$study)),length(unique(out$study))))
data_dir <- dirname(input)
project_dir <- if (tolower(basename(data_dir)) == "data") dirname(data_dir) else data_dir
output_dir <- file.path(project_dir, "outputs")
dir.create(output_dir, recursive=TRUE, showWarnings=FALSE)
output_file <- file.path(output_dir, "dashboard_study_assignments.xlsx")
writexl::write_xlsx(c(list(Summary=summary, `All assignments`=out),by_category,list(Review=out[out[["Review status"]]!="Metadata-supported", ,drop=FALSE])),output_file)
message("Saved: ", normalizePath(output_file, mustWork=TRUE))
