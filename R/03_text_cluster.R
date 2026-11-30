# =====================================================================
# 03_text_cluster.R  -  Cluster the job-ad TEXT, then profile with skills
# Course project: SMBDM (Iezzi)
# Run: source("R/03_text_cluster.R")      (needs outputs/tech_postings.rds from step 2)
#
# Why text and not the 0/1 skill flags?  Postings have ~2 skills on average,
# so Jaccard distances on the flags are mostly ties (silhouette ~0.04 = "no
# structure" on her scale). The text of the ad carries far more information.
#
# Pipeline
#   1. keep postings with >= 2 technical skills (not soft skills)
#   2. clean text: cut equal-opportunity boilerplate, drop generic words
#   3. TF-IDF (unigrams + bigrams)          -> sparse matrix X  (n x terms)
#   4. truncated SVD (= LSA, PCA w/o centring) -> 50 dims, rows scaled to unit
#      length -> Euclidean distance on unit vectors == cosine distance
#      -> k-means here = SPHERICAL k-means (her text-clustering topic)
#   5. choose k: silhouette + within-SS, k = 2..12
#   6. compare k-means vs Ward (hclust ward.D2): ARI, cophenetic correlation
#   7. stability: 30 resamples of 80% of the data (Jaccard per cluster, ARI)
#   8. profile clusters: top terms, over-represented skills, seniority,
#      remote share, salary, typical titles
#   9. save everything for the next steps (network, regression, dashboard)
# =====================================================================

proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
dir.create("outputs", showWarnings = FALSE)

pkgs <- c("data.table", "dplyr", "stringr", "quanteda", "Matrix", "irlba",
          "cluster", "mclust", "ggplot2")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)       # first run: a few minutes
suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(stringr)
  library(quanteda); library(Matrix); library(irlba)
  library(cluster); library(ggplot2)
})

# keep the previous run's results as v1_* (useful in the report: v1 -> v2 = what
# the first clustering showed and why preprocessing was changed)
for (f in c("text_cluster_log.txt", "cluster_summary.csv", "cluster_terms.csv",
            "cluster_skill_lift.csv", "cluster_selection.csv", "clusters.csv",
            "fig_silhouette_by_k.png", "fig_clusters_2d.png")) {
  src <- file.path("outputs", f); dst <- file.path("outputs", paste0("v1_", f))
  if (file.exists(src) && !file.exists(dst)) file.copy(src, dst)
}

# (If the script stops with an error before the end, run  sink()  once.)
sink("outputs/text_cluster_log.txt", split = TRUE)
set.seed(2026)                                # reproducibility

# ---- Settings you can change ----------------------------------------
MIN_TECH <- 2        # minimum number of technical skills to keep a posting
N_DIM    <- 50       # SVD dimensions
K_GRID   <- 2:14     # candidate numbers of clusters
# v1 showed the silhouette is flat (0.05-0.08) and keeps creeping up with k, so it
# cannot choose k. We fix k by interpretability + stability and show the curve.
K_FINAL  <- 9        # set NULL to pick the best silhouette in 4..12 instead
N_BOOT   <- 30       # bootstrap resamples for stability

# ---- 1. Load step-2 results + the description text -------------------
obj  <- readRDS("outputs/tech_postings.rds")
meta <- obj$meta; M <- obj$skills; dict_df <- obj$dict
cat("Step-2 dataset:", nrow(meta), "postings x", ncol(M), "skills\n")

tech_cols <- dict_df$skill[dict_df$group != "practice_soft" & dict_df$skill %in% colnames(M)]
# v1 showed a cluster of project managers / office admins ("duties assigned, safety,
# equipment"): they got in through generic skills. These do not count towards the
# "at least 2 technical skills" rule (they stay in the profiling).
weak_skills <- c("excel", "reporting", "dashboards", "visualization", "api")
core_cols <- setdiff(tech_cols, weak_skills)
n_tech <- rowSums(M[, core_cols, drop = FALSE])
cat("Technical skills per posting:\n"); print(summary(n_tech))

keep <- n_tech >= MIN_TECH
meta <- meta[keep, ]; M <- M[keep, , drop = FALSE]
cat("Kept (>=", MIN_TECH, "technical skills):", nrow(meta), "postings\n")

# description text was not saved in step 2 -> read it again (only 2 columns)
d <- fread("postings.csv", select = c("job_id", "description"), encoding = "UTF-8",
           colClasses = list(character = "job_id"), data.table = FALSE)
txt <- d$description[match(meta$job_id, d$job_id)]
rm(d); invisible(gc())
txt <- iconv(txt, "UTF-8", "UTF-8", sub = "")
stopifnot(!anyNA(txt))

# ---- 2. Clean the text ----------------------------------------------
txt <- str_to_lower(txt)
txt <- str_replace_all(txt, "https?://\\S+|www\\.\\S+|<[^>]+>|&[a-z]+;", " ")
# v1 fixes: curly apostrophes made tokens like "we're"/"you'll"; and one recruiter
# (Dice) pasted the same intro sentence in every ad -> a fake 'cluster' of its own.
txt <- str_replace_all(txt, "[’‘`]", "'")
txt <- str_replace_all(txt, "'(s|re|ll|ve|d|m|t)\\b", "")
txt <- str_replace_all(txt, "dice is the leading[^.]*\\.", " ")

# Cut the equal-opportunity paragraph (usually at the end). Only cut when the
# phrase is in the last 60% of the text, otherwise we would delete the whole ad.
eeo_pat <- paste("equal (employment )?opportunity", "\\beeo\\b", "does not discriminate",
                 "without regard to", "affirmative action", sep = "|")
pos <- str_locate(txt, eeo_pat)[, 1]
cut <- !is.na(pos) & pos > 0.4 * nchar(txt)
txt[cut] <- substr(txt[cut], 1, pos[cut] - 1)
cat("\nEEO boilerplate cut in", sum(cut), "postings (", round(100 * mean(cut)), "%)\n")

# Words that say nothing about the ROLE (legal, benefits, pay, generic HR words).
# Pay words are removed on purpose: salary is a separate variable we model later,
# the clusters should not already "know" it.
generic <- c("equal", "opportunity", "employer", "race", "color", "colour", "religion",
  "sex", "gender", "sexual", "orientation", "identity", "national", "origin", "veteran",
  "status", "disability", "disabled", "protected", "age", "marital", "pregnancy",
  "applicants", "applicant", "employment", "regard", "laws", "law", "accommodation",
  "accommodations", "benefits", "medical", "dental", "vision", "insurance", "401k",
  "paid", "pto", "holiday", "holidays", "vacation", "leave", "salary", "range",
  "compensation", "base", "pay", "bonus", "equity", "please", "apply", "work", "working",
  "team", "company", "role", "position", "job", "experience", "years", "year", "ability",
  "skills", "strong", "including", "will", "must", "etc", "new", "well", "also", "us",
  "can", "s", "required", "preferred", "responsibilities", "qualifications", "requirements",
  # v1: marketing / culture talk and recruiter boilerplate formed their own clusters
  "people", "culture", "employees", "world", "every", "help", "make", "mission", "values",
  "passionate", "join", "together", "love", "impact", "life", "best", "great", "want",
  "looking", "opportunities", "growth", "diverse", "inclusive", "inclusion", "diversity",
  "belonging", "dice", "via", "destination", "experts", "description")

# ---- 3. TF-IDF -------------------------------------------------------
toks <- tokens(txt, remove_punct = TRUE, remove_numbers = TRUE,
               remove_symbols = TRUE, remove_separators = TRUE)
toks <- tokens_remove(toks, c(stopwords("en"), generic))
toks <- tokens_remove(toks, "^.{1,2}$", valuetype = "regex")   # drop 1-2 letter tokens
toks <- tokens_ngrams(toks, n = 1:2)                       # unigrams + bigrams
dfmat <- dfm(toks)
cat("\nVocabulary before trimming:", nfeat(dfmat), "terms\n")
# keep terms found in 1%..50% of postings (too rare = noise, too common = no info)
dfmat <- dfm_trim(dfmat, min_docfreq = 0.01, max_docfreq = 0.5, docfreq_type = "prop")
cat("Vocabulary after trimming: ", nfeat(dfmat), "terms\n")
dfmat <- dfm_tfidf(dfmat, scheme_tf = "logcount")

X  <- as(dfmat, "dgCMatrix")
rs <- sqrt(rowSums(X^2))
ok <- rs > 0                                               # drop empty rows (rare)
if (any(!ok)) cat("Dropped", sum(!ok), "postings with no terms left\n")
X <- Diagonal(x = 1 / rs[ok]) %*% X[ok, ]                  # unit-length rows
colnames(X) <- featnames(dfmat)
meta <- meta[ok, ]; M <- M[ok, , drop = FALSE]
n <- nrow(X); cat("Analysis set:", n, "postings x", ncol(X), "terms\n")

cat("\nMost 'heavy' terms overall (check for leftover boilerplate!):\n")
print(head(sort(colSums(X), decreasing = TRUE), 40))

# ---- 4. SVD (LSA) + unit-length rows ---------------------------------
sv <- irlba(X, nv = N_DIM)
Z  <- sv$u %*% diag(sv$d)
var_expl <- sv$d^2 / sum(X^2)                  # share of total squared norm
cat("\nVariance explained by the first 5 SVD dims (%):", round(100 * var_expl[1:5], 1),
    "\nCumulative, all", N_DIM, "dims (%):", round(100 * sum(var_expl), 1), "\n")
Z <- Z / sqrt(rowSums(Z^2))                    # -> spherical k-means
D <- dist(Z)                                   # Euclidean on unit vectors ~ cosine

# ---- 5. Choose k ------------------------------------------------------
sel <- data.frame(k = K_GRID, silhouette = NA_real_, wss = NA_real_)
for (i in seq_along(K_GRID)) {
  km <- kmeans(Z, centers = K_GRID[i], nstart = 10, iter.max = 100)
  sel$wss[i]        <- km$tot.withinss
  sel$silhouette[i] <- mean(silhouette(km$cluster, D)[, 3])
}
cat("\nk selection (k-means on SVD space):\n"); print(round(sel, 4), row.names = FALSE)
cat("Reminder: silhouette <= 0.25 = no real structure; text usually gives 0.05-0.15.\n")

if (is.null(K_FINAL)) {
  cand <- sel[sel$k >= 4 & sel$k <= 12, ]
  K_FINAL <- cand$k[which.max(cand$silhouette)]
  cat("K_FINAL chosen automatically (best silhouette in 4..12):", K_FINAL, "\n")
}
K <- K_FINAL

# ---- 6. k-means vs Ward ------------------------------------------------
km  <- kmeans(Z, centers = K, nstart = 25, iter.max = 100)
lab <- km$cluster
hc  <- hclust(D, method = "ward.D2")
lab_w <- cutree(hc, k = K)
cat("\nCluster sizes, k-means:\n"); print(table(lab))
cat("Cluster sizes, Ward:\n");      print(table(lab_w))
cat("ARI k-means vs Ward:", round(mclust::adjustedRandIndex(lab, lab_w), 3), "\n")
cat("Cophenetic correlation (Ward):", round(cor(D, cophenetic(hc)), 3), "\n")
sil <- silhouette(lab, D)
cat("Silhouette, final k-means (k =", K, "):", round(mean(sil[, 3]), 3), "\n")
cat("Silhouette by cluster:\n"); print(round(tapply(sil[, 3], lab, mean), 3))

# ---- 7. Stability (bootstrap-style, in the spirit of fpc::clusterboot) ---
ari_b <- numeric(N_BOOT)
jac_b <- matrix(NA_real_, N_BOOT, K)
for (b in seq_len(N_BOOT)) {
  idx  <- sample(n, round(0.8 * n))
  kb   <- kmeans(Z[idx, ], centers = K, nstart = 5, iter.max = 100)$cluster
  ref  <- lab[idx]
  ari_b[b] <- mclust::adjustedRandIndex(kb, ref)
  for (cc in seq_len(K)) {                     # best-matching Jaccard for cluster cc
    A <- ref == cc
    jac_b[b, cc] <- max(sapply(seq_len(K), function(j) {
      B <- kb == j; sum(A & B) / sum(A | B) }))
  }
}
cat("\nStability over", N_BOOT, "resamples (80% of postings):\n")
cat("  mean ARI vs reference:", round(mean(ari_b), 3), "\n")
cat("  mean Jaccard per cluster (>0.75 stable, <0.6 weak):\n")
print(round(colMeans(jac_b), 2))

# ---- 8. Profile the clusters ------------------------------------------
meta$cluster <- lab
meta$salary_clean <- ifelse(!is.na(meta$salary_usd) & meta$salary_usd >= 25000 &
                              meta$salary_usd <= 600000, meta$salary_usd, NA_real_)
cat("\nSalary: usable (25k-600k USD) for", sum(!is.na(meta$salary_clean)), "postings (",
    round(100 * mean(!is.na(meta$salary_clean)), 1), "%)\n")
print(table(meta$pay_period[!is.na(meta$salary_clean)]))

Mt <- M[, tech_cols, drop = FALSE]
share_all <- colMeans(Mt)
terms_out <- list(); skills_out <- list(); summ <- list()

for (k in seq_len(K)) {
  inC <- lab == k
  cen <- colMeans(X[inC, , drop = FALSE])
  tt  <- names(sort(cen, decreasing = TRUE))[1:15]
  share_in <- colMeans(Mt[inC, , drop = FALSE])
  lift <- share_in / share_all
  sk <- names(sort(lift[share_in >= 0.10], decreasing = TRUE))[1:8]
  sk <- sk[!is.na(sk)]
  ti <- names(sort(table(meta$title[inC]), decreasing = TRUE))[1:3]

  cat("\n======== Cluster", k, "| n =", sum(inC), "(", round(100 * mean(inC), 1), "% ) ========\n")
  cat("Top terms :", paste(tt[1:12], collapse = ", "), "\n")
  cat("Skills (over-represented, lift):",
      paste0(sk, " x", round(lift[sk], 1), collapse = ", "), "\n")
  cat("Frequent titles:", paste(ti, collapse = " | "), "\n")
  cat("Senior share:", round(mean(meta$senior[inC], na.rm = TRUE), 2),
      "| remote share:", round(mean(meta$remote_flag[inC]), 2),
      "| median salary:", round(median(meta$salary_clean[inC], na.rm = TRUE)),
      "(n =", sum(!is.na(meta$salary_clean[inC])), ")\n")

  terms_out[[k]]  <- data.frame(cluster = k, rank = 1:15, term = tt)
  skills_out[[k]] <- data.frame(cluster = k, skill = names(lift),
                                share_in = round(share_in, 3), share_all = round(share_all, 3),
                                lift = round(lift, 2))
  summ[[k]] <- data.frame(cluster = k, n = sum(inC), pct = round(100 * mean(inC), 1),
      top_terms = paste(tt[1:6], collapse = ", "), top_skills = paste(sk[1:5], collapse = ", "),
      senior_share = round(mean(meta$senior[inC], na.rm = TRUE), 3),
      remote_share = round(mean(meta$remote_flag[inC]), 3),
      median_salary = round(median(meta$salary_clean[inC], na.rm = TRUE)),
      n_salary = sum(!is.na(meta$salary_clean[inC])),
      jaccard_stability = round(mean(jac_b[, k]), 2),
      silhouette = round(mean(sil[lab == k, 3]), 3))
}

# ---- 9. Plots + save ---------------------------------------------------
sink()
p1 <- ggplot(sel, aes(k, silhouette)) + geom_line() + geom_point() +
  geom_vline(xintercept = K, linetype = 2) + scale_x_continuous(breaks = K_GRID) +
  labs(title = "Silhouette by number of clusters (k-means on LSA space)") + theme_minimal()
ggsave("outputs/fig_silhouette_by_k.png", p1, width = 7, height = 4, dpi = 150)

ix <- sample(n, min(n, 4000))
pc <- data.frame(d1 = Z[ix, 1], d2 = Z[ix, 2], cluster = factor(lab[ix]))
p2 <- ggplot(pc, aes(d1, d2, colour = cluster)) + geom_point(alpha = 0.5, size = 0.8) +
  labs(title = "Postings in LSA space (first 2 dims), coloured by cluster") + theme_minimal()
ggsave("outputs/fig_clusters_2d.png", p2, width = 7, height = 5, dpi = 150)

fwrite(sel, "outputs/cluster_selection.csv")
fwrite(bind_rows(summ), "outputs/cluster_summary.csv")
fwrite(bind_rows(terms_out), "outputs/cluster_terms.csv")
fwrite(bind_rows(skills_out), "outputs/cluster_skill_lift.csv")
fwrite(data.frame(job_id = meta$job_id, cluster = lab, cluster_ward = lab_w,
                  dim1 = Z[, 1], dim2 = Z[, 2]), "outputs/clusters.csv")
saveRDS(list(meta = meta, skills = M, dict = dict_df, Z = Z, labels = lab,
             labels_ward = lab_w, K = K, selection = sel),
        "outputs/text_clusters.rds")
cat("\nSaved in outputs/: text_cluster_log.txt, cluster_summary.csv, cluster_terms.csv,\n",
    "cluster_skill_lift.csv, cluster_selection.csv, clusters.csv, text_clusters.rds,\n",
    "fig_silhouette_by_k.png, fig_clusters_2d.png\n")

# ---- YOUR TURN (before reading the output) ---------------------------
#  (a) After removing the Dice/culture/PM clusters, will the mean silhouette go up,
#      down or stay ~0.07? Will the mean bootstrap ARI (v1: 0.74) go up?
#  (b) Which v1 cluster had the HIGHEST silhouette (0.39) but the LOWEST stability
#      (Jaccard 0.23)? Why is that a perfect example of "high silhouette != meaningful"?
#  (c) Cophenetic correlation of Ward was 0.31. What does it say about trusting the
#      dendrogram, and why do we prefer k-means here?
