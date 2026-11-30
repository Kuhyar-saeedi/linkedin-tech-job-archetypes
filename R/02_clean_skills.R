# =====================================================================
# 02_clean_skills.R  -  Build the analysis dataset + skill matrix
# Course project: SMBDM (Iezzi)
# Run: source("R/02_clean_skills.R")
# What it does:
#   1. keeps "tech" postings (LinkedIn IT function tag OR data/ML title)
#   2. cleans them (empty text, duplicates)
#   3. extracts ~90 skills from the description text with a dictionary
#      -> binary matrix: 1 row per posting, 1 column per skill (0/1)
#   4. builds the variables for later models (seniority, salary, remote)
#   5. saves everything in outputs/
# =====================================================================

proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
dir.create("outputs", showWarnings = FALSE)

pkgs <- c("data.table", "dplyr", "stringr")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
library(data.table); library(dplyr); library(stringr)

# copy all printed output to a log file.
# (If the script stops with an error before the end, run  sink()  once to close the log.)
sink("outputs/cleaning_log.txt", split = TRUE)

# ---- Settings you can change later ----------------------------------
SCOPE    <- "tech"   # "tech" = IT tag OR data/ML title ; "data_titles" = title filter only
MIN_PREV <- 0.01     # drop skills found in fewer than 1% of postings

# ---- 1. Load only the columns we need (saves memory) ----------------
cols <- c("job_id", "company_name", "title", "description", "location",
          "formatted_work_type", "formatted_experience_level", "remote_allowed",
          "normalized_salary", "pay_period", "currency", "views", "applies")
postings <- fread("postings.csv", select = cols, encoding = "UTF-8",
                  colClasses = list(character = "job_id"), data.table = FALSE)
cat("Postings loaded:", nrow(postings), "\n")

# ---- 2. Scope: which postings are 'tech'? ---------------------------
js     <- fread("jobs/job_skills.csv", colClasses = list(character = "job_id"),
                data.table = FALSE)
it_ids <- unique(js$job_id[js$skill_abr == "IT"])        # LinkedIn's own 'IT' tag

title_pat <- paste("data scien", "machine learning", "\\bml\\b", "data analy",
                   "data engineer", "\\bai\\b", "artificial intelligence",
                   "business intelligence", "deep learning", "\\bnlp\\b",
                   "analytics", sep = "|")
postings$is_it_tag     <- postings$job_id %in% it_ids
postings$is_data_title <- str_detect(str_to_lower(postings$title), title_pat)

keep <- if (SCOPE == "tech") postings$is_it_tag | postings$is_data_title else postings$is_data_title
df   <- postings[keep, ]
cat("\nIn scope (", SCOPE, "):", nrow(df), "postings\n")
cat("  of which IT-tagged:", sum(df$is_it_tag),
    "| data/ML title:", sum(df$is_data_title), "\n")

# ---- 3. Clean: empty/short text, duplicates -------------------------
df$description <- iconv(df$description, "UTF-8", "UTF-8", sub = "")  # drop invalid bytes
n0 <- nrow(df)
df <- df %>% filter(!is.na(description), nchar(description) >= 200)
cat("Removed", n0 - nrow(df), "postings with missing/very short description\n")

n1 <- nrow(df)
# Same company + title + text = a repost: keep only the first one, otherwise
# clusters would simply group the copies of the same ad.
df <- df %>% distinct(company_name, title, description, .keep_all = TRUE)
cat("Removed", n1 - nrow(df), "duplicate postings (same company, title, text)\n")
cat("Postings after cleaning:", nrow(df), "\n")

# ---- 4. Skill dictionary (regular expressions) ----------------------
# Each skill = a pattern searched in the description. group = family of skills.
dict <- list()
add <- function(group, ..., cs = FALSE) {      # cs = case-sensitive match?
  x <- list(...)
  for (nm in names(x)) dict[[nm]] <<- list(pattern = x[[nm]], cs = cs, group = group)
}

add("language",
    python = "\\bpython\\b", sql = "\\bsql\\b", java = "\\bjava\\b",
    scala = "\\bscala\\b", javascript = "\\bjavascript\\b|\\bnode\\.?js\\b",
    typescript = "\\btypescript\\b", cpp = "(?<![a-z0-9])c\\+\\+",
    csharp = "(?<![a-z0-9])c#|\\.net\\b", bash = "\\bbash\\b|\\bshell scripting\\b",
    matlab = "\\bmatlab\\b", php = "\\bphp\\b", ruby = "\\bruby\\b")
add("language", r_lang = "(?<![A-Za-z0-9+#&./])R(?![A-Za-z0-9+#&])", cs = TRUE)
add("bi_analytics",
    excel = "\\bexcel\\b", tableau = "\\btableau\\b", power_bi = "power\\s?bi",
    looker = "\\blooker\\b", qlik = "\\bqlik", spss = "\\bspss\\b",
    alteryx = "\\balteryx\\b", dashboards = "\\bdashboards?\\b",
    reporting = "\\breporting\\b", visualization = "\\bvisuali[sz]ation")
add("bi_analytics", sas_sw = "\\bSAS\\b", cs = TRUE)
add("data_eng",
    spark = "\\bspark\\b", hadoop = "\\bhadoop\\b", kafka = "\\bkafka\\b",
    airflow = "\\bairflow\\b", dbt = "\\bdbt\\b", snowflake = "\\bsnowflake\\b",
    databricks = "\\bdatabricks\\b", redshift = "\\bredshift\\b",
    bigquery = "\\bbigquery\\b|\\bbig query\\b", etl = "\\betl\\b|\\belt\\b|data pipelines?",
    data_warehouse = "data warehous", data_modeling = "data model",
    nosql = "\\bnosql\\b", postgres = "\\bpostgres", mysql = "\\bmysql\\b",
    mongodb = "\\bmongo", oracle = "\\boracle\\b", api = "\\bapis?\\b|restful|rest apis?")
add("cloud_devops",
    aws = "\\baws\\b|amazon web services", azure = "\\bazure\\b",
    gcp = "\\bgcp\\b|google cloud", docker = "\\bdocker\\b",
    kubernetes = "\\bkubernetes\\b|\\bk8s\\b", terraform = "\\bterraform\\b",
    git = "\\bgit\\b|\\bgithub\\b|\\bgitlab\\b", cicd = "\\bci/cd\\b|\\bcicd\\b|continuous integration",
    linux = "\\blinux\\b", devops = "\\bdevops\\b", microservices = "microservices?")
add("ml_stats",
    machine_learning = "machine learning", deep_learning = "deep learning",
    nlp = "\\bnlp\\b|natural language", computer_vision = "computer vision",
    tensorflow = "\\btensorflow\\b", pytorch = "\\bpytorch\\b",
    scikit_learn = "scikit|sklearn", pandas = "\\bpandas\\b", numpy = "\\bnumpy\\b",
    keras = "\\bkeras\\b", xgboost = "\\bxgboost\\b|\\blightgbm\\b",
    llm = "\\bllms?\\b|large language model", genai = "generative ai|\\bgenai\\b|\\bgpt\\b",
    mlops = "\\bmlops\\b|model deployment", statistics = "\\bstatistic",
    ab_testing = "a/b test|\\bexperimentation\\b", forecasting = "\\bforecast",
    time_series = "time series", regression = "\\bregression\\b",
    clustering = "\\bclustering\\b", predictive = "predictive model",
    data_mining = "data mining", big_data = "big data")
add("software",
    react = "\\breact(\\.?js)?\\b", angular = "\\bangular\\b", frontend = "front[- ]?end",
    backend = "back[- ]?end", fullstack = "full[- ]?stack", mobile = "\\bandroid\\b|\\bios\\b",
    testing = "\\bqa\\b|test automation|unit test", cybersecurity = "cyber ?security|information security",
    networking = "\\bnetworking\\b|\\btcp/ip\\b", sap = "\\bsap\\b", salesforce = "\\bsalesforce\\b",
    servicenow = "\\bservicenow\\b", jira = "\\bjira\\b")
add("practice_soft",
    agile = "\\bagile\\b|\\bscrum\\b", project_mgmt = "project management",
    stakeholders = "stakeholders?", communication = "communicat", leadership = "\\bleadership\\b|\\bmentor",
    problem_solving = "problem[- ]solving", collaboration = "collaborat|cross[- ]functional",
    degree_bachelor = "bachelor", degree_master = "master'?s|\\bm\\.?s\\.? degree",
    phd = "\\bph\\.?d\\b")

dict_df <- data.frame(skill = names(dict),
                      group = sapply(dict, `[[`, "group"),
                      row.names = NULL)
cat("\nSkills in dictionary:", nrow(dict_df), "\n")

# ---- 5. Build the binary skill matrix -------------------------------
# M[i, s] = 1 if skill s appears in the description of posting i.
desc <- df$description
M <- matrix(FALSE, nrow = nrow(df), ncol = length(dict),
            dimnames = list(NULL, names(dict)))
for (s in names(dict)) {
  M[, s] <- grepl(dict[[s]]$pattern, desc, perl = TRUE, ignore.case = !dict[[s]]$cs)
}

prev <- sort(colMeans(M), decreasing = TRUE)
cat("\nTop 25 skills (share of postings):\n")
print(round(head(prev, 25) * 100, 1))
low <- names(prev)[prev < MIN_PREV]
cat("\nDropped (<", MIN_PREV * 100, "% of postings):",
    if (length(low)) paste(low, collapse = ", ") else "none", "\n")
M <- M[, prev >= MIN_PREV, drop = FALSE]

nsk <- rowSums(M)
cat("\nSkills per posting:\n"); print(summary(nsk))
cat("Postings with 0 skills detected:", sum(nsk == 0), "(removed)\n")
ok <- nsk > 0
df <- df[ok, ]; M <- M[ok, , drop = FALSE]

# ---- 6. Variables for later models ----------------------------------
meta <- df %>%
  transmute(
    job_id, company_name, title, location,
    work_type = formatted_work_type,
    level     = formatted_experience_level,
    is_it_tag, is_data_title,
    # remote_allowed is only 1 or NA in the data: NA probably means "not flagged",
    # so we also look for the word "remote" in title/location.
    remote_flag = as.integer((remote_allowed %in% 1) |
                  str_detect(str_to_lower(paste(title, location)), "remote")),
    senior = case_when(level %in% c("Mid-Senior level", "Director", "Executive") ~ 1L,
                       level %in% c("Entry level", "Internship", "Associate")    ~ 0L,
                       TRUE ~ NA_integer_),
    salary_usd = ifelse(currency == "USD", normalized_salary, NA_real_),
    pay_period, views, applies
  )

cat("\nFinal dataset:", nrow(meta), "postings x", ncol(M), "skills\n")
cat("\nSeniority (1 = mid-senior/director/exec, 0 = entry/associate/intern):\n")
print(table(meta$senior, useNA = "ifany"))
cat("\nRemote flag:\n"); print(table(meta$remote_flag))
cat("\nSalary (USD, normalized) - available for",
    round(mean(!is.na(meta$salary_usd)) * 100, 1), "% of postings:\n")
print(summary(meta$salary_usd))
cat("\nMedian salary by pay_period (check the scale is yearly!):\n")
print(tapply(meta$salary_usd, meta$pay_period, median, na.rm = TRUE))

# ---- 7. Which skills go together? (first look at the network) -------
co <- crossprod(M * 1L)                          # co-occurrence counts
pairs <- which(upper.tri(co), arr.ind = TRUE)
top <- data.frame(skill_a = rownames(co)[pairs[, 1]],
                  skill_b = colnames(co)[pairs[, 2]],
                  n = co[pairs],
                  jaccard = round(co[pairs] / (diag(co)[pairs[, 1]] + diag(co)[pairs[, 2]] - co[pairs]), 3))
top <- top[order(-top$jaccard), ]
cat("\nTop 15 skill pairs by Jaccard similarity (min 100 postings):\n")
print(head(top[top$n >= 100, ], 15), row.names = FALSE)

# ---- 8. Save --------------------------------------------------------
sink()
saveRDS(list(meta = meta, skills = M, dict = dict_df), "outputs/tech_postings.rds")
fwrite(cbind(meta, M * 1L), "outputs/tech_skill_matrix.csv")      # no description text
fwrite(data.frame(skill = names(prev), share = round(prev, 4)), "outputs/skill_prevalence.csv")
fwrite(top, "outputs/skill_pairs.csv")
cat("\nSaved: tech_postings.rds, tech_skill_matrix.csv, skill_prevalence.csv,\n",
    "skill_pairs.csv, cleaning_log.txt (all in outputs/)\n")

# ---- YOUR TURN (before reading the output) --------------------------
#  (a) Which 3 skills do you expect to be most common in IT postings?
#  (b) Which two skills will have the highest Jaccard similarity?
#  (c) Do you expect salary to be reported for more or fewer than 30% of postings?
