# =====================================================================
# 05_regression.R  -  What do skills and roles tell us about SENIORITY and PAY?
# Course project: SMBDM (Iezzi)
# Run: source("R/05_regression.R")        (needs outputs/text_clusters.rds)
#
# Two questions
#   Q1 (logistic regression)  P(posting is mid-senior or above) ~ role archetype,
#      remote, contract type, number of technical skills, + (model B) stated years
#      of experience and degree.  -> odds ratios, Wald CI, LR test, AIC
#   Q2 (linear regression)    log(salary) ~ same covariates -> % effects with
#      heteroscedasticity-robust SEs, VIF, diagnostics
#   Q3 (LASSO, 10-fold CV)    Do the individual skills add predictive power
#      BEYOND the role archetype? (the "so what" of the whole project)
#
# Reading the results: these are ASSOCIATIONS in advertised postings (selection:
# only ~30% show a salary). No causal claims.
# =====================================================================

proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
dir.create("outputs", showWarnings = FALSE)

pkgs <- c("data.table", "dplyr", "stringr", "glmnet", "car", "lmtest", "sandwich", "ggplot2")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(stringr)
  library(glmnet); library(car); library(lmtest); library(sandwich); library(ggplot2)
})

sink("outputs/regression_log.txt", split = TRUE)
set.seed(2026)

# ---- 1. Data ------------------------------------------------------------
obj <- readRDS("outputs/text_clusters.rds")
meta <- obj$meta; M <- obj$skills; dict_df <- obj$dict; lab <- obj$labels; K <- obj$K
tech_cols <- dict_df$skill[dict_df$group != "practice_soft" & dict_df$skill %in% colnames(M)]
core_cols <- setdiff(tech_cols, c("excel", "reporting", "dashboards", "visualization", "api"))
Mt <- 1L * M[, core_cols, drop = FALSE]

# name the archetypes from their top terms (so names follow the data, not the label order)
tt <- fread("outputs/cluster_terms.csv")
rules <- list(ml_data_science = c("machine_learning", "deep_learning"),
              data_engineering = c("etl", "data_pipelines", "data_engineer"),
              devops_sre = c("devops", "terraform"),
              web_fullstack = c("javascript", "react", "front-end"),
              analytics_bi = c("analytics", "tableau"),
              sysadmin_network = c("network", "windows"),
              contract_java = c("onsite", "spring_boot", "contract"),
              it_project_testing = c("testing", "functional"))
cl_name <- rep(NA_character_, K)
for (k in seq_len(K)) {
  top <- tt$term[tt$cluster == k & tt$rank <= 12]
  for (nm in names(rules))
    if (any(rules[[nm]] %in% top) && !(nm %in% cl_name)) { cl_name[k] <- nm; break }
}
if (sum(is.na(cl_name)) == 1) cl_name[is.na(cl_name)] <- "software_generalist" else
  cl_name[is.na(cl_name)] <- paste0("other_", which(is.na(cl_name)))
cat("Archetype names:\n"); print(data.frame(cluster = seq_len(K), name = cl_name, n = as.integer(table(lab))))
meta$archetype <- cl_name[lab]

# extra features from the text: stated years of experience, master/PhD mentioned
d <- fread("postings.csv", select = c("job_id", "description"), encoding = "UTF-8",
           colClasses = list(character = "job_id"), data.table = FALSE)
txt <- str_to_lower(iconv(d$description[match(meta$job_id, d$job_id)], "UTF-8", "UTF-8", sub = ""))
rm(d); invisible(gc())
yrs <- str_match_all(txt, "(\\d{1,2})\\s*\\+?\\s*(?:years|yrs|year)\\b")
meta$req_years <- sapply(yrs, function(m) if (nrow(m) == 0) NA_real_ else max(as.numeric(m[, 2])))
meta$req_years[!is.na(meta$req_years) & meta$req_years > 15] <- NA     # ignore silly values
meta$has_years   <- as.integer(!is.na(meta$req_years))
meta$req_years0  <- ifelse(is.na(meta$req_years), 0, meta$req_years)
meta$masters_phd <- as.integer(str_detect(txt, "master'?s|\\bph\\.?d\\b|doctorate"))
meta$work_type2  <- factor(ifelse(meta$work_type %in% c("Full-time", "Contract"), meta$work_type, "Other"))
meta$n_tech      <- rowSums(Mt)
cat("\nStated years of experience found in", round(100 * mean(meta$has_years)), "% of postings",
    "| master/PhD mentioned in", round(100 * mean(meta$masters_phd)), "%\n")

ref_arch <- names(which.max(table(meta$archetype)))       # reference level = largest archetype
meta$archetype <- relevel(factor(meta$archetype), ref = ref_arch)
cat("Reference archetype for all models:", ref_arch, "\n")

dropconst <- function(X) X[, apply(X, 2, sd) > 0, drop = FALSE]

# ---- 2. Q1: logistic regression - seniority --------------------------------
i1 <- which(!is.na(meta$senior))
d1 <- droplevels(meta[i1, ])
cat("\n================ Q1. Logistic regression: senior (1) vs entry/associate (0) ================\n")
cat("Postings with a seniority label:", nrow(d1), "| share senior:", round(mean(d1$senior), 3), "\n")

fA <- senior ~ archetype + remote_flag + work_type2 + n_tech
fB <- update(fA, . ~ . + has_years + req_years0 + masters_phd)
mA <- glm(fA, family = binomial, data = d1)
mB <- glm(fB, family = binomial, data = d1)
cat("\nAIC  model A (archetype + controls):", round(AIC(mA), 1),
    "| model B (+ years, degree):", round(AIC(mB), 1), "\n")
cat("McFadden pseudo-R2  A:", round(1 - mA$deviance / mA$null.deviance, 3),
    "| B:", round(1 - mB$deviance / mB$null.deviance, 3), "\n")
cat("Likelihood-ratio test A vs B:\n"); print(anova(mA, mB, test = "Chisq"))

ct <- summary(mB)$coefficients
orT <- data.frame(term = rownames(ct), OR = exp(ct[, 1]),
                  lo = exp(ct[, 1] - 1.96 * ct[, 2]), hi = exp(ct[, 1] + 1.96 * ct[, 2]),
                  p = ct[, 4], row.names = NULL)
cat("\nOdds ratios, model B (Wald 95% CI):\n"); print(orT %>% mutate(across(-term, ~ round(.x, 3))))
cat("\nVIF model B (multicollinearity, >5 is a concern):\n"); print(round(car::vif(mB), 2))

# ---- 3. Q2: linear regression - salary ------------------------------------
i2 <- which(!is.na(meta$salary_clean))
d2 <- droplevels(meta[i2, ])
d2$log_sal <- log(d2$salary_clean)
d2$senior_f <- factor(ifelse(is.na(d2$senior), "unknown", ifelse(d2$senior == 1, "senior", "junior")),
                      levels = c("junior", "senior", "unknown"))
cat("\n================ Q2. Linear regression: log(salary) ================\n")
cat("Postings with a usable salary:", nrow(d2), "\n")
cat("Median salary by archetype:\n")
print(round(sort(tapply(d2$salary_clean, d2$archetype, median), decreasing = TRUE)))

l1 <- lm(log_sal ~ archetype + senior_f + remote_flag + work_type2, data = d2)
l2 <- update(l1, . ~ . + n_tech + req_years0 + has_years + masters_phd)
cat("\nR2 / adj R2   model 1:", round(summary(l1)$r.squared, 3), "/", round(summary(l1)$adj.r.squared, 3),
    "| model 2:", round(summary(l2)$r.squared, 3), "/", round(summary(l2)$adj.r.squared, 3), "\n")
cat("F test model 1 vs 2:\n"); print(anova(l1, l2))
cat("\nBreusch-Pagan test (H0: constant variance):\n"); print(bptest(l2))
rb <- coeftest(l2, vcov. = vcovHC(l2, type = "HC3"))          # robust (HC3) standard errors
eff <- data.frame(term = rownames(rb), pct = 100 * (exp(rb[, 1]) - 1),
                  lo = 100 * (exp(rb[, 1] - 1.96 * rb[, 2]) - 1),
                  hi = 100 * (exp(rb[, 1] + 1.96 * rb[, 2]) - 1), p = rb[, 4], row.names = NULL)
cat("\nBaseline salary (intercept = junior, reference archetype, all other variables 0): USD",
    round(exp(rb[1, 1])), "\n")
eff <- eff[eff$term != "(Intercept)", ]     # the intercept is a level, not a % effect
cat("\nEffect on salary in % (exp(beta)-1), robust 95% CI, model 2:\n")
print(eff %>% mutate(across(-term, ~ round(.x, 3))))
cat("\nVIF model 2:\n"); print(round(car::vif(l2), 2))

# ---- 4. Q3: do individual skills add information? (LASSO, 10-fold CV) -----------
cat("\n================ Q3. LASSO: predictive value of skills beyond the archetype ================\n")
cv_perf <- function(X, y, family, type, foldid) {
  fit <- cv.glmnet(dropconst(X), y, family = family, alpha = 1, foldid = foldid, type.measure = type)
  list(fit = fit, best = if (type == "auc") max(fit$cvm) else min(fit$cvm))
}
# -- seniority (AUC) --
S1  <- as.matrix(Mt[i1, ]); storage.mode(S1) <- "double"
X0  <- model.matrix(~ archetype + remote_flag + work_type2 + n_tech, d1)[, -1]
Xe  <- model.matrix(~ has_years + req_years0 + masters_phd, d1)[, -1]
f1  <- sample(rep(1:10, length.out = nrow(d1)))
r_s <- list(`skills only`            = cv_perf(S1, d1$senior, "binomial", "auc", f1),
            `archetype + controls`   = cv_perf(X0, d1$senior, "binomial", "auc", f1),
            `archetype + controls + skills` = cv_perf(cbind(X0, S1), d1$senior, "binomial", "auc", f1),
            `... + years + degree`   = cv_perf(cbind(X0, S1, Xe), d1$senior, "binomial", "auc", f1))
cmp1 <- data.frame(target = "senior (CV AUC)", spec = names(r_s), score = round(sapply(r_s, `[[`, "best"), 3))
cat("\nSeniority - cross-validated AUC (0.5 = coin flip):\n"); print(cmp1, row.names = FALSE)
b1 <- coef(r_s[[4]]$fit, s = "lambda.1se"); b1 <- b1[b1[, 1] != 0 & rownames(b1) != "(Intercept)", , drop = FALSE]
cat("\nLASSO (lambda.1se) kept", nrow(b1), "variables for seniority; strongest:\n")
b1d <- data.frame(variable = rownames(b1), coef = round(b1[, 1], 3), row.names = NULL)
print(head(b1d[order(-abs(b1d$coef)), ], 15), row.names = FALSE)

# -- salary (CV R2 on log scale) --
S2  <- as.matrix(Mt[i2, ]); storage.mode(S2) <- "double"
Z0  <- model.matrix(~ archetype + senior_f + remote_flag + work_type2 + n_tech, d2)[, -1]
Ze  <- model.matrix(~ has_years + req_years0 + masters_phd, d2)[, -1]
f2  <- sample(rep(1:10, length.out = nrow(d2)))
r2f <- function(r) 1 - r$best / var(d2$log_sal)
r_p <- list(`skills only`            = cv_perf(S2, d2$log_sal, "gaussian", "mse", f2),
            `archetype + controls`   = cv_perf(Z0, d2$log_sal, "gaussian", "mse", f2),
            `archetype + controls + skills` = cv_perf(cbind(Z0, S2), d2$log_sal, "gaussian", "mse", f2),
            `... + years + degree`   = cv_perf(cbind(Z0, S2, Ze), d2$log_sal, "gaussian", "mse", f2))
cmp2 <- data.frame(target = "log salary (CV R2)", spec = names(r_p), score = round(sapply(r_p, r2f), 3))
cat("\nSalary - cross-validated R2 (share of log-salary variance predicted out of sample):\n")
print(cmp2, row.names = FALSE)
b2 <- coef(r_p[[4]]$fit, s = "lambda.1se"); b2 <- b2[b2[, 1] != 0 & rownames(b2) != "(Intercept)", , drop = FALSE]
cat("\nLASSO (lambda.1se) kept", nrow(b2), "variables for salary; strongest (log points):\n")
b2d <- data.frame(variable = rownames(b2), coef = round(b2[, 1], 3), row.names = NULL)
print(head(b2d[order(-abs(b2d$coef)), ], 15), row.names = FALSE)

# ---- 5. Figures + save -------------------------------------------------------
sink()
p1 <- ggplot(d2, aes(reorder(archetype, salary_clean, median), salary_clean)) +
  geom_boxplot(outlier.alpha = 0.3) + coord_flip(ylim = c(30000, 330000)) +
  labs(x = NULL, y = "salary (USD, yearly-normalised)", title = "Advertised salary by role archetype") +
  theme_minimal()
ggsave("outputs/fig_salary_by_archetype.png", p1, width = 8, height = 5, dpi = 150)

ea <- eff[grepl("^archetype", eff$term), ]; ea$term <- sub("^archetype", "", ea$term)
p2 <- ggplot(ea, aes(reorder(term, pct), pct, ymin = lo, ymax = hi)) +
  geom_pointrange() + geom_hline(yintercept = 0, linetype = 2) + coord_flip() +
  labs(x = NULL, y = paste0("% salary difference vs ", ref_arch, " (robust 95% CI)"),
       title = "Salary premium by archetype, controlling for seniority, remote, contract type") +
  theme_minimal()
ggsave("outputs/fig_salary_effects.png", p2, width = 8, height = 5, dpi = 150)

png("outputs/fig_salary_diagnostics.png", width = 1400, height = 1100, res = 150)
par(mfrow = c(2, 2)); plot(l2); dev.off()

fwrite(orT, "outputs/logit_odds_ratios.csv")
fwrite(eff, "outputs/salary_effects.csv")
fwrite(rbind(cmp1, cmp2), "outputs/model_comparison.csv")
fwrite(b1d, "outputs/lasso_seniority_vars.csv"); fwrite(b2d, "outputs/lasso_salary_vars.csv")
saveRDS(list(mA = mA, mB = mB, l1 = l1, l2 = l2, archetypes = cl_name), "outputs/regression_models.rds")
cat("\nSaved in outputs/: regression_log.txt, logit_odds_ratios.csv, salary_effects.csv,\n",
    "model_comparison.csv, lasso_*_vars.csv, regression_models.rds, 3 figures\n")

# ---- YOUR TURN (before reading the output) ---------------------------
#  (a) Which archetype do you expect to have the highest odds of being senior, and
#      which the highest salary premium? Will they be the same one?
#  (b) Stated years of experience: will it raise the seniority AUC a lot? Is that
#      "cheating" as a predictor? What question does model A answer that B does not?
#  (c) If skills add only ~0.01 to the CV AUC / R2 beyond the archetype, how do you
#      read that for the claim "learn skill X to earn more"?
