# =====================================================================
# 06_fuzzy_methods.R  -  Soft archetypes: fuzzy c-means + method comparison  (v2)
# Course project: SMBDM (Iezzi)
# Run: source("R/06_fuzzy_methods.R")     (needs text_clusters.rds + regression_models.rds)
#
# Why: the silhouette of the 9 archetypes is only ~0.06 and some clusters are
# "stable but not separated". Job ads are often HYBRIDS (a data scientist who is
# also a data engineer). Hard clustering forces one label; fuzzy c-means gives each
# posting a membership degree u_ik in [0,1] for every archetype (sum_k u_ik = 1).
#
# v1 LESSON (kept for the report): fuzzy c-means on the full 50-dimensional LSA space
# COLLAPSED: every membership became exactly 1/c (PC = 1/c, NPC = 0) for m >= 1.5.
# In high dimensions all distances look alike ("concentration of distances"), the
# centres slide onto the grand mean and the algorithm returns the trivial solution.
# Fix: (1) run fuzzy c-means in a LOW-dimensional space (first D_FUZZ principal
# components of the LSA space) and (2) use a fuzzifier m close to 1, chosen from a grid
# as the fuzziest value that does not collapse.
#
# Pipeline
#   1. reduce to D_FUZZ dimensions; start from the k-means centres so that archetype k
#      means the same thing in both solutions
#   2. sensitivity to the fuzzifier m -> choose m
#   3. validity indices (her list): PC, NPC, partition entropy PE, Xie-Beni XB for c=2..12
#   4. which archetypes overlap? how crisp is each archetype? hybrid postings
#   5. method comparison on the same data: k-means, Ward, CLARA (k-medoids), fuzzy -> ARI
#   6. save memberships (dashboard: "posting X is 55% data eng, 30% ML, ...")
# =====================================================================

proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
dir.create("outputs", showWarnings = FALSE)

pkgs <- c("data.table", "dplyr", "e1071", "cluster", "mclust", "ggplot2")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
suppressPackageStartupMessages({ library(data.table); library(dplyr); library(e1071)
                                 library(cluster); library(ggplot2) })

# keep the collapsed v1 results for the report
for (f in c("fuzzy_log.txt", "fuzzy_validity.csv", "fuzzy_memberships.csv")) {
  src <- file.path("outputs", f); dst <- file.path("outputs", paste0("v1_", f))
  if (file.exists(src) && !file.exists(dst)) file.copy(src, dst)
}

sink("outputs/fuzzy_log.txt", split = TRUE)
set.seed(2026)

# ---- Settings -----------------------------------------------------------
D_FUZZ <- 10                          # dimensions used by fuzzy c-means
M_GRID <- c(1.05, 1.1, 1.15, 1.2, 1.3, 1.4, 1.5, 2)
M_FUZZ <- NULL                        # NULL = choose automatically from M_GRID (see below)
C_GRID <- 2:12

# ---- 1. Data ------------------------------------------------------------
obj  <- readRDS("outputs/text_clusters.rds")
Z    <- obj$Z; lab <- obj$labels; lab_w <- obj$labels_ward; K <- obj$K; meta <- obj$meta
reg  <- readRDS("outputs/regression_models.rds")
arch <- reg$archetypes                                     # names of the K archetypes
n <- nrow(Z)
cat("Postings:", n, "| LSA dimensions:", ncol(Z), "| archetypes:", K, "\n")

pc   <- prcomp(Z, center = TRUE)
Zr   <- pc$x[, seq_len(D_FUZZ)]
cat("Fuzzy c-means runs on the first", D_FUZZ, "principal components of the LSA space (",
    round(100 * sum(pc$sdev[seq_len(D_FUZZ)]^2) / sum(pc$sdev^2), 1), "% of its variance)\n")

validity <- function(fc, Z, m) {
  U <- fc$membership; V <- fc$centers; cN <- ncol(U)
  PC  <- mean(rowSums(U^2))                                # 1/c (fully fuzzy) ... 1 (crisp)
  NPC <- (cN * PC - 1) / (cN - 1)                          # normalised: 0 ... 1
  PE  <- -mean(rowSums(ifelse(U > 0, U * log(U), 0)))      # 0 (crisp) ... log(c)
  d2  <- outer(rowSums(Z^2), rowSums(V^2), `+`) - 2 * Z %*% t(V)   # squared distances to centres
  vd  <- as.matrix(dist(V))^2; diag(vd) <- Inf
  XB  <- sum(U^m * d2) / (nrow(Z) * min(vd))               # compactness / separation, LOWER is better
  c(PC = PC, NPC = NPC, PE = PE, XB = XB)
}
fit_fcm <- function(Z, centers, m) cmeans(Z, centers = centers, m = m, iter.max = 300,
                                          dist = "euclidean", method = "cmeans")
cen0 <- t(sapply(seq_len(K), function(k) colMeans(Zr[lab == k, , drop = FALSE])))

# ---- 2. Choose the fuzzifier m -----------------------------------------------
sens <- do.call(rbind, lapply(M_GRID, function(mm) {
  f <- fit_fcm(Zr, cen0, mm); v <- validity(f, Zr, mm)
  data.frame(m = mm, PC = round(v[["PC"]], 3), NPC = round(v[["NPC"]], 3),
             XB = round(v[["XB"]], 4),
             median_max_u = round(median(apply(f$membership, 1, max)), 3),
             ARI_vs_kmeans = round(mclust::adjustedRandIndex(max.col(f$membership), lab), 3))
}))
cat("\nSensitivity to the fuzzifier m (c =", K, ", ", D_FUZZ, "dimensions):\n"); print(sens, row.names = FALSE)
cat("m -> 1: crisp, almost hard clustering | large m: memberships -> 1/c = ", round(1 / K, 3), " (collapse)\n")
if (is.null(M_FUZZ)) {
  ok <- sens$NPC >= 0.15 & sens$NPC <= 0.85          # neither collapsed nor practically crisp
  M_FUZZ <- if (any(ok)) max(sens$m[ok]) else min(M_GRID)
  cat("M_FUZZ chosen automatically = the fuzziest m with 0.15 <= NPC <= 0.85:", M_FUZZ, "\n")
}

# ---- 3. Validity indices over c --------------------------------------------
val <- do.call(rbind, lapply(C_GRID, function(cN) {
  km <- kmeans(Zr, centers = cN, nstart = 10, iter.max = 100)
  fc <- fit_fcm(Zr, km$centers, M_FUZZ)
  data.frame(c = cN, t(round(validity(fc, Zr, M_FUZZ), 4)))
}))
cat("\nFuzzy c-means validity indices (m =", M_FUZZ, "):\n"); print(val, row.names = FALSE)
cat("PC/NPC: higher = crisper | PE: lower = crisper | XB: lower = better compact+separated.\n",
    "PC/NPC/PE favour small c by construction - read them with XB and the shape of the curve.\n")

# ---- 4. Final fuzzy solution aligned with the k-means archetypes -------------
fc   <- fit_fcm(Zr, cen0, M_FUZZ)
U    <- fc$membership; colnames(U) <- arch
maxu <- apply(U, 1, max); lab_f <- max.col(U, ties.method = "first")
cat("\nFinal fuzzy solution c =", K, "m =", M_FUZZ, ":\n"); print(round(validity(fc, Zr, M_FUZZ), 4))
cat("Maximum membership: median", round(median(maxu), 3), "| mean", round(mean(maxu), 3),
    "| uniform 1/c would be", round(1 / K, 3), "\n")
cat("Share of postings with max membership < 0.5 ('hybrids'):", round(100 * mean(maxu < 0.5), 1), "%\n")
cat("Share with max membership >= 0.8 ('pure'):", round(100 * mean(maxu >= 0.8), 1), "%\n")

fl <- factor(lab_f, levels = seq_len(K))
crisp <- data.frame(archetype = arch, n = as.integer(table(fl)),
                    mean_max_u = round(as.numeric(tapply(maxu, fl, mean)), 3),
                    pct_hybrid = round(100 * as.numeric(tapply(maxu < 0.5, fl, mean)), 1))
cat("\nHow crisp is each archetype (by its fuzzy hard assignment)?\n")
print(crisp[order(-crisp$mean_max_u), ], row.names = FALSE)

O  <- crossprod(U) / n                                      # average joint membership
On <- O / sqrt(outer(diag(O), diag(O)))                     # normalised overlap (1 on the diagonal)
pr <- which(upper.tri(On), arr.ind = TRUE)
ov <- data.frame(a = arch[pr[, 1]], b = arch[pr[, 2]], overlap = round(On[pr], 3))
ov <- ov[order(-ov$overlap), ]
cat("\nMost overlapping archetype pairs (normalised joint membership):\n"); print(head(ov, 10), row.names = FALSE)
cat("Least overlapping pairs:\n"); print(tail(ov, 5), row.names = FALSE)

second <- apply(U, 1, function(u) order(u, decreasing = TRUE)[2])
meta$main <- arch[lab_f]; meta$second <- arch[second]; meta$max_u <- round(maxu, 3)
thr <- quantile(maxu, 0.1)                                  # the 10% most ambiguous postings
hyb <- meta[maxu <= thr, c("title", "main", "second", "max_u")]
cat("\nExamples of the most hybrid postings (max membership <=", round(thr, 3), "):\n")
print(head(hyb[sample(nrow(hyb), min(12, nrow(hyb))), ], 12), row.names = FALSE)
cat("\nMost frequent (main, second) pairs among all postings:\n")
print(head(sort(table(paste(meta$main, "->", meta$second)), decreasing = TRUE), 8))

# ---- 5. Method comparison --------------------------------------------------
cl <- clara(Z, k = K, metric = "euclidean", samples = 50, sampsize = 1000, pamLike = TRUE)
labs <- list(kmeans = lab, ward = lab_w, clara = cl$clustering, fuzzy_argmax = lab_f)
ari <- outer(names(labs), names(labs), Vectorize(function(a, b)
  mclust::adjustedRandIndex(labs[[a]], labs[[b]])))
dimnames(ari) <- list(names(labs), names(labs))
cat("\nPairwise ARI between four clustering methods (same data, same K):\n"); print(round(ari, 3))
D <- dist(Z)
cat("\nMean silhouette (full LSA space):  k-means", round(mean(silhouette(lab, D)[, 3]), 3),
    "| Ward", round(mean(silhouette(lab_w, D)[, 3]), 3),
    "| CLARA", round(mean(silhouette(cl$clustering, D)[, 3]), 3),
    "| fuzzy argmax", round(mean(silhouette(lab_f, D)[, 3]), 3), "\n")

# ---- 6. Plots + save --------------------------------------------------------
sink()
pv <- reshape(val[, c("c", "NPC", "XB")], direction = "long", varying = c("NPC", "XB"),
              v.names = "value", timevar = "index", times = c("NPC (higher = crisper)", "XB (lower = better)"),
              idvar = "c")
p1 <- ggplot(pv, aes(c, value)) + geom_line() + geom_point() + facet_wrap(~ index, scales = "free_y") +
  geom_vline(xintercept = K, linetype = 2) + scale_x_continuous(breaks = C_GRID) +
  labs(title = "Fuzzy c-means validity indices", x = "number of clusters c") + theme_minimal()
ggsave("outputs/fig_fuzzy_validity.png", p1, width = 9, height = 4, dpi = 150)

p2 <- ggplot(data.frame(max_u = maxu), aes(max_u)) + geom_histogram(bins = 40, fill = "grey40") +
  geom_vline(xintercept = 1 / K, linetype = 2) +
  labs(x = "highest membership of a posting", y = "postings",
       title = "How 'pure' are postings? (dashed = 1/c, complete ambiguity)") + theme_minimal()
ggsave("outputs/fig_fuzzy_max_membership.png", p2, width = 7, height = 4, dpi = 150)

fwrite(val, "outputs/fuzzy_validity.csv")
fwrite(sens, "outputs/fuzzy_m_sensitivity.csv")
fwrite(crisp, "outputs/fuzzy_archetype_crispness.csv")
fwrite(ov, "outputs/fuzzy_overlap_pairs.csv")
fwrite(data.frame(method = rownames(ari), round(ari, 3)), "outputs/method_comparison_ari.csv")
fwrite(cbind(data.frame(job_id = meta$job_id, title = meta$title, main = meta$main,
                        second = meta$second, max_u = meta$max_u), round(U, 3)),
       "outputs/fuzzy_memberships.csv")
cat("\nSaved in outputs/: fuzzy_log.txt, fuzzy_validity.csv, fuzzy_m_sensitivity.csv,\n",
    "fuzzy_archetype_crispness.csv, fuzzy_overlap_pairs.csv, method_comparison_ari.csv,\n",
    "fuzzy_memberships.csv, 2 figures\n")

# ---- YOUR TURN (before reading the output) ---------------------------
#  (a) In v1 every membership was exactly 1/9. Why does a LOWER-dimensional space and a
#      smaller m rescue the algorithm? (hint: what happens to distances between random
#      points as the number of dimensions grows?)
#  (b) Which two archetypes will overlap most? Which will be the crispest?
#  (c) If k-means, Ward, CLARA and fuzzy agree only with ARI around 0.3-0.4, is that
#      reassuring or worrying for the claim that "9 archetypes exist"?
