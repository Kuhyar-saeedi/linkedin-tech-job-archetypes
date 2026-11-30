# =====================================================================
# 07_prepare_app_data.R  -  Collect the small result files the dashboard needs
# Run: source("R/07_prepare_app_data.R")      (after scripts 03-06)
# Writes:  app/data/*.csv   (a few hundred KB in total; no raw LinkedIn text)
# Then launch the dashboard with:  shiny::runApp("app")
# =====================================================================

proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
pkgs <- c("data.table", "dplyr")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
suppressPackageStartupMessages({ library(data.table); library(dplyr) })

dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
rd <- function(f) {
  p <- file.path("outputs", f)
  if ("job_id" %in% names(fread(p, nrows = 0)))
    fread(p, colClasses = list(character = "job_id"), data.table = FALSE)
  else fread(p, data.table = FALSE)
}

# archetype names = column names of the membership table (in cluster order 1..K)
fm  <- rd("fuzzy_memberships.csv")
K   <- nrow(rd("cluster_summary.csv"))
arch_names <- colnames(fm)[(ncol(fm) - K + 1):ncol(fm)]
cat("Archetypes (cluster 1..K):", paste(arch_names, collapse = ", "), "\n")

# 1. archetype table
arch <- rd("cluster_summary.csv")
arch$name <- arch_names[arch$cluster]
fwrite(arch, "app/data/archetypes.csv")

# 2. posting map: LSA coordinates + hard archetype + fuzzy information
cl  <- rd("clusters.csv")
pts <- cl %>% left_join(fm[, c("job_id", "title", "second", "max_u")], by = "job_id") %>%
  mutate(archetype = arch_names[cluster],
         dim1 = round(dim1, 4), dim2 = round(dim2, 4)) %>%
  select(job_id, title, archetype, second, max_u, dim1, dim2)
fwrite(pts, "app/data/points.csv")

# 3. skill lift by archetype
lift <- rd("cluster_skill_lift.csv")
lift$archetype <- arch_names[lift$cluster]
fwrite(lift, "app/data/skill_lift.csv")

# 4. everything else: straight copies
copy <- c(skill_network_nodes.csv = "network_nodes.csv", skill_network_edges.csv = "network_edges.csv",
          skill_network_sensitivity.csv = "network_sensitivity.csv",
          salary_effects.csv = "salary_effects.csv", logit_odds_ratios.csv = "odds_ratios.csv",
          model_comparison.csv = "model_comparison.csv", cluster_selection.csv = "cluster_selection.csv",
          fuzzy_overlap_pairs.csv = "fuzzy_overlap_pairs.csv", fuzzy_m_sensitivity.csv = "fuzzy_m_sensitivity.csv",
          fuzzy_archetype_crispness.csv = "fuzzy_crispness.csv", method_comparison_ari.csv = "method_ari.csv")
for (f in names(copy)) {
  stopifnot(file.exists(file.path("outputs", f)))
  file.copy(file.path("outputs", f), file.path("app/data", copy[[f]]), overwrite = TRUE)
}
cat("\nWrote", length(list.files("app/data")), "files to app/data:\n"); print(list.files("app/data"))
cat("\nNext:  install.packages(c('shiny','bslib','plotly','visNetwork','DT'))  then  shiny::runApp('app')\n")
