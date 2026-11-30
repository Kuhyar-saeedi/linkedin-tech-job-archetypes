# =====================================================================
# 01_explore.R  -  First look at the LinkedIn job postings data
# Course project: Statistical Methods for Big Data Management (Iezzi)
# Run in RStudio:  source("R/01_explore.R")   (or open it and press Ctrl+Shift+Enter)
# What it does: loads postings.csv, checks structure / missing values /
# duplicates, previews the data & ML job titles, and saves small files
# in outputs/ that I can read to build the next step.
# =====================================================================

# ---- 0. Setup -------------------------------------------------------
proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
dir.create("outputs", showWarnings = FALSE)

pkgs <- c("data.table", "dplyr", "stringr")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
library(data.table)   # fread(): very fast CSV reader, needed for a 500 MB file
library(dplyr)
library(stringr)

# ---- 1. Load --------------------------------------------------------
t0 <- Sys.time()
postings <- fread("postings.csv", encoding = "UTF-8", data.table = FALSE)
cat("Loaded in", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "seconds\n")

# ---- 2. Structure: unit, variables, types ---------------------------
# Course idea (SMBDM_1): rows = statistical units, columns = variables.
cat("\nRows (postings):", nrow(postings), "| Columns (variables):", ncol(postings), "\n\n")
print(names(postings))

# ---- 3. Missing values per column (% NA or empty string) ------------
miss <- sapply(postings, function(x) mean(is.na(x) | x == "") * 100)
cat("\n% missing per column (highest first):\n")
print(round(sort(miss, decreasing = TRUE), 1))

# ---- 4. Duplicates --------------------------------------------------
if ("job_id" %in% names(postings))
  cat("\nDuplicated job_id:", sum(duplicated(postings$job_id)), "\n")
if ("description" %in% names(postings))
  cat("Duplicated descriptions:", sum(duplicated(postings$description)), "\n")

# ---- 5. Categorical variables (only those that exist) ---------------
cat_cols <- intersect(c("formatted_work_type", "formatted_experience_level",
                        "remote_allowed", "work_type", "pay_period", "currency"),
                      names(postings))
for (v in cat_cols) {
  cat("\n---", v, "---\n")
  print(sort(table(postings[[v]], useNA = "ifany"), decreasing = TRUE))
}

# ---- 6. Text length (the 'description' column is unstructured text) -
if ("description" %in% names(postings)) {
  cat("\nCharacters per description:\n")
  print(summary(nchar(postings$description)))
}

# ---- 7. Which postings are data / ML roles? (preview filter) --------
pattern <- paste("data scien", "machine learning", "\\bml\\b", "data analy",
                 "data engineer", "\\bai\\b", "artificial intelligence",
                 "business intelligence", "deep learning", "\\bnlp\\b",
                 "analytics", sep = "|")
is_data <- str_detect(str_to_lower(postings$title), pattern)
cat("\nPostings matching the data/ML title filter:", sum(is_data, na.rm = TRUE),
    "of", nrow(postings), "\n")
cat("\nTop 25 matching titles:\n")
print(head(sort(table(postings$title[which(is_data)]), decreasing = TRUE), 25))

# ---- 8. Save small files for the next step --------------------------
# 8a. Schema: name, type, % missing, first non-empty example
schema <- data.frame(
  column      = names(postings),
  class       = sapply(postings, function(x) class(x)[1]),
  pct_missing = round(miss, 1),
  example     = sapply(postings, function(x) {
    v <- x[!is.na(x) & x != ""][1]
    substr(as.character(v), 1, 60)
  }),
  row.names = NULL
)
fwrite(schema, "outputs/schema.csv")

# 8b. Sample of 3000 data/ML postings (full columns, incl. description)
set.seed(123)                       # reproducible sample
idx <- which(is_data)
idx <- if (length(idx) > 3000) sample(idx, 3000) else idx
fwrite(postings[idx, ], "outputs/postings_sample_data_roles.csv")

cat("\nDone. Saved outputs/schema.csv and outputs/postings_sample_data_roles.csv\n")

# ---- YOUR TURN (before you look at the output!) ---------------------
# Write down a guess for each, then compare with what R printed:
#  (a) What % of postings have a salary (min/med/max)?
#  (b) What % are data/ML titles?
#  (c) Which variable will have the most missing values, and why?
